(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseOperations.Import
open PulseModelsImport
module Cplusplus = PulseModelsCpp
module GenericArrayBackedCollection = PulseModelsGenericArrayBackedCollection
module StringSet = Caml.Set.Make (String)

let mk_java_field pkg clazz field =
  Fieldname.make (Typ.JavaClass (JavaClassName.make ~package:(Some pkg) ~classname:clazz)) field


let load_field path field location obj astate =
  let* astate, field_addr =
    PulseOperations.eval_access path Read location obj (FieldAccess field) astate
  in
  let+ astate, field_val =
    PulseOperations.eval_access path Read location field_addr Dereference astate
  in
  let astate =
    add_dependency_for_load_field (fst field_addr) (fst obj) astate
    |> add_dependency_for_load_field (fst field_val) (fst field_addr)
  in
  (astate, field_addr, field_val)


let write_field path field new_val location ~ref addr astate =
  let* astate, field_addr =
    PulseOperations.eval_access path Write location addr (FieldAccess field) astate
  in
  let astate =
    add_dependency_for_write_field (fst field_addr)
      ~ref:(Option.map ~f:(fun x -> fst x) ref)
      (fst addr) (fst new_val) astate
  in
  PulseOperations.write_deref path location ~ref:field_addr ~obj:new_val astate


let instance_of (argv, hist) typeexpr : model =
 fun {location; path; ret= ret_id, _} astate ->
  let event = Hist.call_event path location "Java.instanceof" in
  let res_addr = AbstractValue.mk_fresh () in
  match typeexpr with
  | Exp.Sizeof {typ} ->
      let<+> astate = PulseArithmetic.and_equal_instanceof res_addr argv typ astate in
      PulseOperations.write_id ret_id (res_addr, Hist.add_event path event hist) astate
  (* The type expr is sometimes a Var expr but this is not expected.
     This seems to be introduced by inline mechanism of Java synthetic methods during preanalysis *)
  | _ ->
      astate |> Basic.ok_continue


let call_may_throw_exception (exn : JavaClassName.t) : model =
 fun {location; path; analysis_data} astate ->
  let ret_addr = AbstractValue.mk_fresh () in
  let exn_name = JavaClassName.to_string exn in
  let desc = Printf.sprintf "throw_%s" exn_name in
  let ret_alloc_hist = Hist.single_alloc path location desc in
  let typ = Typ.mk_struct (Typ.JavaClass exn) in
  let astate = PulseOperations.add_dynamic_type typ ret_addr astate in
  let ret_var = Procdesc.get_ret_var analysis_data.proc_desc in
  let astate, ref = PulseOperations.eval_var path location ret_var astate in
  let obj = (ret_addr, ret_alloc_hist) in
  let<*> astate = PulseOperations.write_deref path location ~ref ~obj astate in
  [Ok (ExceptionRaised astate)]


let throw : model = fun _ astate -> [Ok (ExceptionRaised astate)]
(* Note that the Java frontend should have inserted an assignment of the
   thrown object to the `ret` variable just before this instruction. *)

module Object = struct
  (* naively modeled as shallow copy. *)
  let clone src_pointer_hist : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "Object.clone" in
    let<*> astate, obj =
      PulseOperations.eval_access path Read location src_pointer_hist Dereference astate
    in
    let astate = add_dependency_for_load_field (fst obj) (fst src_pointer_hist) astate in
    let<+> astate, obj_copy = PulseOperations.shallow_copy path location obj astate in
    let astate =
      PulseOperations.write_id ret_id
        (fst obj_copy, Hist.add_event path event (snd obj_copy))
        astate
    in
    add_dependency_for_return (Var.of_id ret_id) (fst obj_copy) astate
end

module Arrays = struct
  let as_list ~desc array : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let ret_val = AbstractValue.mk_fresh () in
    let astate = PulseOperations.write_id ret_id (ret_val, Hist.single_event path event) astate in
    let ret_var = Var.of_id ret_id in
    let astate =
      add_dependency_for_return ret_var (fst array) astate
      |> PulseOperations.add_nested_addr_dependency_to_var ret_var (fst array)
    in
    [Ok (ContinueProgram astate)]
end

module Iterator = struct
  let backing_collection =
    mk_java_field "java.util" "Iterator" "__infer_model_backing_iterator_collection"


  (* Besides the generic backing array used by [remove], the iterator remembers the collection it
     iterates, so that [CollectionIterator.next] can return the elements [Collection.add] stored. *)
  let constructor ~desc init : model =
   fun {path; location; ret} astate ->
    let event = Hist.call_event path location desc in
    let ref = (AbstractValue.mk_fresh (), Hist.single_event path event) in
    let<*> astate =
      GenericArrayBackedCollection.Iterator.construct path location event ~init ~ref astate
    in
    let<+> astate = write_field path backing_collection init location ~ref:None ref astate in
    let astate = add_dependency_for_load_field (fst ref) (fst init) astate in
    PulseOperations.write_id (fst ret) ref astate
    |> add_dependency_for_return (Var.of_id (fst ret)) (fst ref)


  (* {curr -> v_c } is modified to {curr -> v_fresh} and writes to array[v_c] *)
  let remove ~desc iter : model =
   fun {path; location} astate ->
    let event = Hist.call_event path location desc in
    let new_index = AbstractValue.mk_fresh () in
    let<*> astate, (curr_index, curr_index_hist) =
      GenericArrayBackedCollection.Iterator.to_internal_pointer path Read location iter astate
    in
    let<*> astate =
      PulseOperations.write_field path location ~ref:iter
        GenericArrayBackedCollection.Iterator.internal_pointer
        ~obj:(new_index, Hist.add_event path event curr_index_hist)
        astate
    in
    let new_elem = AbstractValue.mk_fresh () in
    let<*> astate, arr = GenericArrayBackedCollection.eval path Read location iter astate in
    let astate =
      add_dependency_for_load_field (fst arr) (fst iter) astate
      |> add_dependency_for_load_field (fst arr) curr_index
    in
    let<+> astate =
      PulseOperations.write_arr_index path location ~ref:arr ~index:curr_index
        ~obj:(new_elem, Hist.add_event path event curr_index_hist)
        astate
    in
    astate
end

module Resource = struct
  let allocate_aux ~exn_class_name ((this, _) as this_obj) delegation_opt : model =
   fun ({location; callee_procname; path; analysis_data= {tenv}} as model_data) astate ->
    let[@warning "-8"] (Some (Typ.JavaClass class_name)) =
      Procname.get_class_type_name callee_procname
    in
    let allocator = Attribute.JavaResource class_name in
    let astate =
      PulseTaintOperations.taint_allocation tenv path location
        ~typ_desc:(Typ.Tstruct (Typ.JavaClass class_name)) ~alloc_desc:"Java resource"
        ~allocator:(Some allocator) this astate
    in
    let post = PulseOperations.allocate allocator location this astate in
    let delegated_state =
      let<+> post =
        Option.value_map delegation_opt ~default:(Ok post) ~f:(fun obj ->
            write_field path PulseOperations.ModeledField.delegated_release obj location ~ref:None
              this_obj post )
      in
      post
    in
    let exn_state =
      Option.value_map exn_class_name ~default:[] ~f:(fun cn ->
          call_may_throw_exception (JavaClassName.from_string cn) model_data astate )
    in
    delegated_state @ exn_state


  let allocate ?exn_class_name this_arg : model = allocate_aux ~exn_class_name this_arg None

  let allocate_with_delegation ?exn_class_name () this_arg delegation : model =
    allocate_aux ~exn_class_name this_arg (Some delegation)


  let inputstream_resource_usage_modeled_throws_IOException =
    StringSet.of_list ["available"; "read"; "reset"; "skip"]


  let inputstream_resource_usage_modeled_do_not_throws = StringSet.of_list ["mark"; "markSupported"]

  let reader_resource_usage_modeled_throws_IOException =
    StringSet.of_list ["read"; "ready"; "reset"; "skip"]


  let reader_resource_usage_modeled_do_not_throws = StringSet.of_list ["mark"; "markSupported"]

  let writer_resource_usage_modeled = StringSet.of_list ["flush"; "write"]

  let use ~exn_class_name : model =
    let exn = JavaClassName.from_string exn_class_name in
    fun model_data astate ->
      Ok (ContinueProgram astate) :: call_may_throw_exception exn model_data astate


  let writer_append this : model =
    let exn = JavaClassName.from_string "java.IO.IOException" in
    fun model_data astate ->
      let return_this_state =
        Basic.id_first_arg ~desc:"java.io.PrintWriter.append" this model_data astate
      in
      let throw_IOException_state = call_may_throw_exception exn model_data astate in
      return_this_state @ throw_IOException_state


  let release this : model =
   fun _ astate ->
    PulseOperations.java_resource_release ~recursive:true (fst this) astate |> Basic.ok_continue


  let release_this_only this : model =
   fun _ astate ->
    PulseOperations.java_resource_release ~recursive:false (fst this) astate |> Basic.ok_continue
end

module Collection = struct
  let pkg_name = "java.util"

  let class_name = "Collection"

  let fst_field = mk_java_field pkg_name class_name "__infer_model_backing_collection_fst"

  let snd_field = mk_java_field pkg_name class_name "__infer_model_backing_collection_snd"

  let is_empty_field = mk_java_field pkg_name class_name "__infer_model_backing_collection_empty"

  let init ~desc this : model =
   fun {path; location} astate ->
    let event = Hist.call_event path location desc in
    let fresh_val = (AbstractValue.mk_fresh (), Hist.single_event path event) in
    let is_empty_value = AbstractValue.mk_fresh () in
    let init_value = AbstractValue.mk_fresh () in
    (* The two internal fields are initially set to null *)
    let<*> astate =
      write_field path fst_field
        (init_value, Hist.single_event path event)
        location ~ref:None fresh_val astate
    in
    let<*> astate =
      write_field path snd_field
        (init_value, Hist.single_event path event)
        location ~ref:None fresh_val astate
    in
    (* The empty field is initially set to true *)
    let<*> astate =
      write_field path is_empty_field
        (is_empty_value, Hist.single_event path event)
        location ~ref:None fresh_val astate
    in
    let<*> astate =
      PulseOperations.write_deref path location ~ref:this ~obj:fresh_val astate
      >>= PulseArithmetic.and_eq_int init_value IntLit.zero
      >>= PulseArithmetic.and_eq_int is_empty_value IntLit.one
    in
    astate |> Basic.ok_continue


  let add_common ~desc coll new_elem ?new_val : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let ret_value = AbstractValue.mk_fresh () in
    let<*> astate, coll_val =
      PulseOperations.eval_access path Read location coll Dereference astate
    in
    (* reads fst_field from collection *)
    let<*> astate, _, (fst_val, _) = load_field path fst_field location coll_val astate in
    (* mark the remove element as always reachable *)
    let astate = PulseOperations.always_reachable fst_val astate in
    (* in maps, every new value is marked as always reachable *)
    let astate =
      Option.value_map new_val ~default:astate ~f:(fun (obj, _) ->
          PulseOperations.always_reachable obj astate )
    in
    (* reads snd_field from collection *)
    let<*> astate, snd_addr, snd_val = load_field path snd_field location coll_val astate in
    (* fst_field takes value stored in snd_field *)
    let<*> astate = write_field path fst_field snd_val location ~ref:(Some coll) coll_val astate in
    (* snd_field takes new value given *)
    let astate =
      add_dependency_for_write_field (fst snd_addr)
        ~ref:(Option.map ~f:(fun x -> fst x) (Some coll))
        (fst coll_val) (fst new_elem) astate
    in
    let<*> astate = PulseOperations.write_deref path location ~ref:snd_addr ~obj:new_elem astate in
    (* Collection.add returns a boolean, in this case the return always has value one *)
    let<*> astate =
      PulseArithmetic.and_eq_int ret_value IntLit.one astate
      >>| PulseOperations.write_id ret_id (ret_value, Hist.single_event path event)
      >>| add_dependency_for_return (Var.of_id ret_id) ret_value
    in
    (* empty field set to false if the collection was empty *)
    let<*> astate, _, (is_empty_val, hist) =
      load_field path is_empty_field location coll_val astate
    in
    if PulseArithmetic.is_known_zero astate is_empty_val then astate |> Basic.ok_continue
    else
      let is_empty_new_val = AbstractValue.mk_fresh () in
      let<*> astate =
        write_field path is_empty_field
          (is_empty_new_val, Hist.add_event path event hist)
          location ~ref:(Some coll) coll_val astate
        >>= PulseArithmetic.and_eq_int is_empty_new_val IntLit.zero
      in
      astate |> Basic.ok_continue


  let add ~desc coll new_elem : model = add_common ~desc coll new_elem

  let add_all_from_collection ~desc coll src : model =
   fun ({path; location; _} as model_data) astate ->
    let<*> astate, src_val =
      PulseOperations.eval_access path Read location src Dereference astate
    in
    let astate = add_dependency_for_load_field (fst src_val) (fst src) astate in
    let<*> astate, _, src_fst = load_field path fst_field location src_val astate in
    let<*> astate, _, src_snd = load_field path snd_field location src_val astate in
    let continue_with_second post =
      add_common ~desc coll src_snd model_data post
      |> List.map ~f:(function
           | Ok (ContinueProgram astate) ->
               Ok (ContinueProgram astate)
           | result ->
               result )
    in
    add_common ~desc coll src_fst model_data astate
    |> List.concat_map ~f:(function
         | Ok (ContinueProgram post) ->
             continue_with_second post
         | result ->
             [result] )


  let add_all ~desc args : model =
   fun model_data astate ->
    match args with
    | [ {ProcnameDispatcher.Call.FuncArg.arg_payload= coll}
      ; {ProcnameDispatcher.Call.FuncArg.arg_payload= src} ] ->
        add_all_from_collection ~desc coll src model_data astate
    | _ ->
        astate |> Basic.ok_continue


  let update path coll new_val new_val_hist event location ret_id astate =
    (* case0: element not present in collection *)
    let<*> astate, coll_val =
      PulseOperations.eval_access path Read location coll Dereference astate
    in
    let<*> astate, _, fst_val = load_field path fst_field location coll_val astate in
    let<*> astate, _, snd_val = load_field path snd_field location coll_val astate in
    let is_empty_val = AbstractValue.mk_fresh () in
    let<*> astate' =
      write_field path is_empty_field
        (is_empty_val, Hist.single_event path event)
        location ~ref:(Some coll) coll_val astate
    in
    (* case1: fst_field is updated *)
    let astate1 =
      write_field path fst_field
        (new_val, Hist.add_event path event new_val_hist)
        location ~ref:None coll astate'
      >>| PulseOperations.write_id ret_id fst_val
      >>| add_dependency_for_return (Var.of_id ret_id) (fst fst_val)
      |> Basic.map_continue
    in
    (* case2: snd_field is updated *)
    let astate2 =
      write_field path snd_field
        (new_val, Hist.add_event path event new_val_hist)
        location ~ref:None coll astate'
      >>| PulseOperations.write_id ret_id snd_val
      >>| add_dependency_for_return (Var.of_id ret_id) (fst snd_val)
      |> Basic.map_continue
    in
    [Ok (Basic.continue astate); astate1; astate2]


  let set coll (new_val, new_val_hist) : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "Collection.set()" in
    update path coll new_val new_val_hist event location ret_id astate


  let remove_at path ~desc coll location ret_id astate =
    let event = Hist.call_event path location desc in
    let new_val = AbstractValue.mk_fresh () in
    let<*> astate = PulseArithmetic.and_eq_int new_val IntLit.zero astate in
    update path coll new_val ValueHistory.epoch event location ret_id astate


  (* Auxiliary function that updates the state by:
     (1) assuming that value to be removed is equal to field value
     (2) assigning field to null value
     Collection.remove should return a boolean. In this case, the return val is one *)
  let remove_elem_found path coll coll_val elem field_addr field_val ret_id location event astate =
    let null_val = AbstractValue.mk_fresh () in
    let ret_val = AbstractValue.mk_fresh () in
    let is_empty_val = AbstractValue.mk_fresh () in
    let* astate =
      write_field path is_empty_field
        (is_empty_val, Hist.single_event path event)
        location ~ref:(Some coll) coll_val astate
    in
    let* astate =
      PulseArithmetic.and_eq_int null_val IntLit.zero astate
      >>= PulseArithmetic.and_eq_int ret_val IntLit.one
    in
    let* astate =
      PulseArithmetic.prune_binop ~negated:false Binop.Eq (AbstractValueOperand elem)
        (AbstractValueOperand field_val) astate
    in
    let+ astate =
      PulseOperations.write_deref path location ~ref:field_addr
        ~obj:(null_val, Hist.single_event path event)
        astate
    in
    PulseOperations.write_id ret_id (ret_val, Hist.single_event path event) astate
    |> add_dependency_for_return (Var.of_id ret_id) ret_val


  let remove_obj path ~desc coll (elem, _) location ret_id astate =
    let event = Hist.call_event path location desc in
    let<*> astate, coll_val =
      PulseOperations.eval_access path Read location coll Dereference astate
    in
    let<*> astate, fst_addr, (fst_val, _) = load_field path fst_field location coll_val astate in
    let<*> astate, snd_addr, (snd_val, _) = load_field path snd_field location coll_val astate in
    (* case1: given element is equal to fst_field *)
    let astate1 =
      remove_elem_found path coll coll_val elem fst_addr fst_val ret_id location event astate
      |> Basic.map_continue
    in
    (* case2: given element is equal to snd_field *)
    let astate2 =
      remove_elem_found path coll coll_val elem snd_addr snd_val ret_id location event astate
      |> Basic.map_continue
    in
    (* case 3: given element is not equal to the fst AND not equal to the snd *)
    let astate3 =
      PulseArithmetic.prune_binop ~negated:true Binop.Eq (AbstractValueOperand elem)
        (AbstractValueOperand fst_val) astate
      >>= PulseArithmetic.prune_binop ~negated:true Binop.Eq (AbstractValueOperand elem)
            (AbstractValueOperand snd_val)
      |> Basic.map_continue
    in
    [astate1; astate2; astate3]


  let remove ~desc args : model =
   fun {path; location; ret= ret_id, _} astate ->
    match args with
    | [ {ProcnameDispatcher.Call.FuncArg.arg_payload= coll_arg}
      ; {ProcnameDispatcher.Call.FuncArg.arg_payload= elem_arg; typ} ] -> (
      match typ.desc with
      | Tint _ ->
          (* Case of remove(int index) *)
          remove_at path ~desc coll_arg location ret_id astate
      | _ ->
          (* Case of remove(Object o) *)
          remove_obj path ~desc coll_arg elem_arg location ret_id astate )
    | _ ->
        astate |> Basic.ok_continue


  let is_empty ~desc coll : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<*> astate, coll_val =
      PulseOperations.eval_access path Read location coll Dereference astate
    in
    let<*> astate, _, (is_empty_val, hist) =
      load_field path is_empty_field location coll_val astate
    in
    PulseOperations.write_id ret_id (is_empty_val, Hist.add_event path event hist) astate
    |> add_dependency_for_return (Var.of_id ret_id) is_empty_val
    |> Basic.ok_continue


  let clear ~desc coll : model =
   fun {path; location} astate ->
    let hist = Hist.single_call path location desc in
    let null_val = AbstractValue.mk_fresh () in
    let is_empty_val = AbstractValue.mk_fresh () in
    let<*> astate, coll_val =
      PulseOperations.eval_access path Read location coll Dereference astate
    in
    let<*> astate =
      write_field path fst_field (null_val, hist) location ~ref:(Some coll) coll_val astate
    in
    let<*> astate =
      write_field path snd_field (null_val, hist) location ~ref:(Some coll) coll_val astate
    in
    let<*> astate =
      write_field path is_empty_field (is_empty_val, hist) location ~ref:(Some coll) coll_val astate
    in
    let<+> astate =
      PulseArithmetic.and_eq_int null_val IntLit.zero astate
      >>= PulseArithmetic.and_eq_int is_empty_val IntLit.one
    in
    astate
end

module CollectionIterator = struct
  (* The collection [Iterator.constructor] remembered keeps its elements in the [Collection] model's
     fst and snd fields. Read both: a collection that was never filled by the model yields fields
     of its precondition, so the element still depends on the object it came from. *)
  let load_elements path location iter astate =
    let* astate, _, coll = load_field path Iterator.backing_collection location iter astate in
    let* astate, coll_val =
      PulseOperations.eval_access path Read location coll Dereference astate
    in
    let astate = add_dependency_for_load_field (fst coll_val) (fst coll) astate in
    let* astate, _, fst_elem = load_field path Collection.fst_field location coll_val astate in
    let+ astate, _, snd_elem = load_field path Collection.snd_field location coll_val astate in
    (astate, coll, [fst_elem; snd_elem])


  (* One disjunct per element: the returned value depends on that element, the iterator and the
     collection, which is how a guard on it is blamed on the field that stored it. *)
  let return_element path event ret_id iter coll astate (elem, elem_hist) =
    let ret_var = Var.of_id ret_id in
    PulseOperations.write_id ret_id (elem, Hist.add_event path event elem_hist) astate
    |> add_dependency_for_return ret_var elem
    |> add_dependency_for_return ret_var (fst iter)
    |> add_dependency_for_return ret_var (fst coll)
    |> Basic.ok_continue


  (* [Collection.init] leaves its element fields null, so a field known to be null is an empty slot,
     not an element. A [null] stored by [add] cannot be told apart and is dropped as well. *)
  let stored_elements astate elems =
    List.filter elems ~f:(fun (elem, _) -> not (PulseArithmetic.is_known_zero astate elem))


  (* With no stored element left, the element is unknown, as before the collection was tracked. *)
  let elements_or_unknown path event astate elems =
    match stored_elements astate elems with
    | [] ->
        [(AbstractValue.mk_fresh (), Hist.single_event path event)]
    | stored ->
        stored


  let next ~desc iter : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<*> astate, coll, elems = load_elements path location iter astate in
    elements_or_unknown path event astate elems
    |> List.concat_map ~f:(return_element path event ret_id iter coll astate)
end

module Map = struct
  let pkg_name = "java.util"

  let class_name = "Map"

  let key_field = mk_java_field pkg_name class_name "__infer_model_backing_map_key"

  let value_field = mk_java_field pkg_name class_name "__infer_model_backing_map_value"

  let is_empty_field = mk_java_field pkg_name class_name "__infer_model_backing_map_empty"

  let init ~desc this : model =
   fun {path; location} astate ->
    let event = Hist.call_event path location desc in
    let fresh_val = (AbstractValue.mk_fresh (), Hist.single_event path event) in
    let is_empty_value = AbstractValue.mk_fresh () in
    let init_value = AbstractValue.mk_fresh () in
    (* The two internal fields are initially set to null *)
    let<*> astate =
      write_field path key_field
        (init_value, Hist.single_event path event)
        location ~ref:None fresh_val astate
    in
    let<*> astate =
      write_field path value_field
        (init_value, Hist.single_event path event)
        location ~ref:None fresh_val astate
    in
    (* The empty field is initially set to true *)
    let<*> astate =
      write_field path is_empty_field
        (is_empty_value, Hist.single_event path event)
        location ~ref:None fresh_val astate
    in
    let<*> astate =
      PulseOperations.write_deref path location ~ref:this ~obj:fresh_val astate
      >>= PulseArithmetic.and_eq_int init_value IntLit.zero
      >>= PulseArithmetic.and_eq_int is_empty_value IntLit.one
    in
    astate |> Basic.ok_continue


  let put ~desc coll key value : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<*> astate, coll_val =
      PulseOperations.eval_access path Read location coll Dereference astate
    in
    (* writes key to key_field *)
    let<*> astate = write_field path key_field key location ~ref:(Some coll) coll_val astate in
    (* writes value to value_field *)
    let<*> astate = write_field path value_field value location ~ref:(Some coll) coll_val astate in
    (* Map.put returns a value, in this case the return always returns value *)
    PulseOperations.write_id ret_id (fst value, Hist.single_event path event) astate
    |> add_dependency_for_return (Var.of_id ret_id) (fst value)
    |> Basic.ok_continue


  (* Auxiliary function that updates the state by:
     (1) assuming that value to be removed is equal to field value
     (2) assigning field to null value
     Map.remove should return a value. In this case, the return val is value_val *)
  let remove_found path coll coll_val key key_addr key_val value_addr value_val ret_id location
      event astate =
    let null_val = AbstractValue.mk_fresh () in
    let is_empty_val = AbstractValue.mk_fresh () in
    let* astate =
      write_field path is_empty_field
        (is_empty_val, Hist.single_event path event)
        location ~ref:(Some coll) coll_val astate
    in
    let* astate = PulseArithmetic.and_eq_int null_val IntLit.zero astate in
    let* astate =
      PulseArithmetic.prune_binop ~negated:false Binop.Eq (AbstractValueOperand key)
        (AbstractValueOperand key_val) astate
    in
    let* astate =
      PulseOperations.write_deref path location ~ref:key_addr
        ~obj:(null_val, Hist.single_event path event)
        astate
    in
    let+ astate =
      PulseOperations.write_deref path location ~ref:value_addr
        ~obj:(null_val, Hist.single_event path event)
        astate
    in
    PulseOperations.write_id ret_id (value_val, Hist.single_event path event) astate
    |> add_dependency_for_return (Var.of_id ret_id) value_val


  let remove_obj path ~desc coll (key, _) location ret_id astate =
    let event = Hist.call_event path location desc in
    let<*> astate, coll_val =
      PulseOperations.eval_access path Read location coll Dereference astate
    in
    let<*> astate, key_addr, (key_val, _) = load_field path key_field location coll_val astate in
    let<*> astate, value_addr, (value_val, _) =
      load_field path value_field location coll_val astate
    in
    (* case1: given key is equal to key_field *)
    let astate1 =
      remove_found path coll coll_val key key_addr key_val value_addr value_val ret_id location
        event astate
      |> Basic.map_continue
    in
    (* case 2: given key is not equal to the key_field *)
    let astate2 =
      PulseArithmetic.prune_binop ~negated:true Binop.Eq (AbstractValueOperand key)
        (AbstractValueOperand key_val) astate
      |> Basic.map_continue
    in
    [astate1; astate2]


  let remove ~desc args : model =
   fun {path; location; ret= ret_id, _} astate ->
    match args with
    | [ {ProcnameDispatcher.Call.FuncArg.arg_payload= coll_arg}
      ; {ProcnameDispatcher.Call.FuncArg.arg_payload= key} ] ->
        remove_obj path ~desc coll_arg key location ret_id astate
    | _ ->
        astate |> Basic.ok_continue


  let is_empty ~desc coll : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<*> astate, coll_val =
      PulseOperations.eval_access path Read location coll Dereference astate
    in
    let<*> astate, _, (is_empty_val, hist) =
      load_field path is_empty_field location coll_val astate
    in
    PulseOperations.write_id ret_id (is_empty_val, Hist.add_event path event hist) astate
    |> add_dependency_for_return (Var.of_id ret_id) is_empty_val
    |> Basic.ok_continue


  let clear ~desc coll : model =
   fun {path; location} astate ->
    let hist = Hist.single_call path location desc in
    let null_val = AbstractValue.mk_fresh () in
    let is_empty_val = AbstractValue.mk_fresh () in
    let<*> astate, coll_val =
      PulseOperations.eval_access path Read location coll Dereference astate
    in
    let<*> astate =
      write_field path key_field (null_val, hist) location ~ref:(Some coll) coll_val astate
    in
    let<*> astate =
      write_field path value_field (null_val, hist) location ~ref:(Some coll) coll_val astate
    in
    let<*> astate =
      write_field path is_empty_field (is_empty_val, hist) location ~ref:(Some coll) coll_val astate
    in
    let<+> astate =
      PulseArithmetic.and_eq_int null_val IntLit.zero astate
      >>= PulseArithmetic.and_eq_int is_empty_val IntLit.one
    in
    astate


  (* Auxiliary function that changes the state by
     (1) assuming that internal is_empty field has unknown value
     (2) in such case we can return 0 *)
  let get_key_coll_is_empty path is_empty_val is_empty_expected_val event location ret_id astate =
    let not_found_val = AbstractValue.mk_fresh () in
    let* astate =
      PulseArithmetic.prune_binop ~negated:false Binop.Eq (AbstractValueOperand is_empty_val)
        (AbstractValueOperand is_empty_expected_val) astate
      >>= PulseArithmetic.and_eq_int not_found_val IntLit.zero
    in
    let hist = Hist.single_event path event in
    let astate =
      PulseOperations.write_id ret_id (not_found_val, hist) astate
      |> add_dependency_for_return (Var.of_id ret_id) is_empty_val
      |> add_dependency_for_return (Var.of_id ret_id) is_empty_expected_val
      |> add_dependency_for_return (Var.of_id ret_id) not_found_val
    in
    PulseOperations.invalidate path
      (StackAddress (Var.of_id ret_id, hist))
      location (ConstantDereference IntLit.zero)
      (not_found_val, Hist.single_event path event)
      astate


  (* Auxiliary function that splits the state into three, considering the case that
     the internal is_empty field is not known to have unknown value *)
  let get_key_coll_not_known_empty key key_val value_val ret_id path event astate =
    (* case 1: given key is not equal to the key_field *)
    let null_val = AbstractValue.mk_fresh () in
    let astate1 =
      PulseArithmetic.prune_binop ~negated:true Eq (AbstractValueOperand key)
        (AbstractValueOperand key_val) astate
      >>= PulseArithmetic.and_eq_int null_val IntLit.zero
      >>| PulseOperations.write_id ret_id (null_val, Hist.single_event path event)
      >>| add_dependency_for_return (Var.of_id ret_id) key
      >>| add_dependency_for_return (Var.of_id ret_id) key_val
      >>| add_dependency_for_return (Var.of_id ret_id) null_val
      |> Basic.map_continue
    in
    (* case 2: given key is equal to key_field *)
    let astate2 =
      PulseArithmetic.prune_binop ~negated:false Eq (AbstractValueOperand key)
        (AbstractValueOperand key_val) astate
      >>| PulseOperations.write_id ret_id (value_val, Hist.single_event path event)
      >>| add_dependency_for_return (Var.of_id ret_id) key
      >>| add_dependency_for_return (Var.of_id ret_id) key_val
      >>| add_dependency_for_return (Var.of_id ret_id) value_val
      |> Basic.map_continue
    in
    (* case 3: the modeled key/value pair is not the one we are querying, but the map may still
       contain another entry for [key]. Keep an additional non-null branch so we do not lose
       successful lookups when the abstraction only remembers a representative entry. *)
    let found_val = AbstractValue.mk_fresh () in
    let astate3 =
      PulseArithmetic.and_positive found_val astate
      >>| PulseOperations.write_id ret_id (found_val, Hist.single_event path event)
      >>| add_dependency_for_return (Var.of_id ret_id) key
      >>| add_dependency_for_return (Var.of_id ret_id) found_val
      |> Basic.map_continue
    in
    [astate1; astate2; astate3]


  let get ~desc coll (key, _) : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<*> astate, coll_val =
      PulseOperations.eval_access path Read location coll Dereference astate
    in
    let astate = add_dependency_for_load_field (fst coll_val) (fst coll) astate in
    let<*> astate, _, (is_empty_val, _) = load_field path is_empty_field location coll_val astate in
    (* case 1: map is empty *)
    let true_val = AbstractValue.mk_fresh () in
    let astate1 =
      get_key_coll_is_empty path is_empty_val true_val event location ret_id astate
      |> Basic.map_continue
    in
    (* case 2: map is not known to be empty *)
    let astates2 =
      let<*> astate2, _, (key_val, _) = load_field path key_field location coll_val astate in
      let<*> astate2, _, (value_val, _) = load_field path value_field location coll_val astate2 in
      let<*> astate2 =
        PulseArithmetic.prune_binop ~negated:true Binop.Eq (AbstractValueOperand is_empty_val)
          (AbstractValueOperand true_val) astate2
      in
      get_key_coll_not_known_empty key key_val value_val ret_id path event astate2
    in
    let ret_var = Var.of_id ret_id in
    let add_collection_dependency result =
      PulseResult.map result ~f:(function
        | ContinueProgram astate ->
            let astate =
              add_dependency_for_return ret_var (fst coll) astate
              |> PulseOperations.add_nested_addr_dependency_to_var ret_var (fst coll)
            in
            ContinueProgram astate
        | exec_state ->
            exec_state )
    in
    List.map ~f:add_collection_dependency (astate1 :: astates2)
end

module Integer = struct
  let internal_int = mk_java_field "java.lang" "Integer" "__infer_model_backing_int"

  let load_backing_int path location this astate =
    let* astate, obj = PulseOperations.eval_access path Read location this Dereference astate in
    load_field path internal_int location obj astate


  let construct path this_address init_value event location astate =
    let this = (AbstractValue.mk_fresh (), Hist.single_event path event) in
    let* astate, int_field =
      PulseOperations.eval_access path Write location this (FieldAccess internal_int) astate
    in
    let astate =
      add_dependency_for_write_field (fst int_field) ~ref:None (fst this) (fst init_value) astate
    in
    let astate =
      add_dependency_for_write_field (fst this_address) ~ref:None (fst this) (fst init_value) astate
    in
    let* astate = PulseOperations.write_deref path location ~ref:int_field ~obj:init_value astate in
    PulseOperations.write_deref path location ~ref:this_address ~obj:this astate


  let init this_address init_value : model =
   fun {path; location} astate ->
    let event = Hist.call_event path location "Integer.init" in
    let<+> astate = construct path this_address init_value event location astate in
    astate


  let equals this arg : model =
   fun {path; location; ret= ret_id, _} astate ->
    let<*> astate, _int_addr1, (int1, hist1) = load_backing_int path location this astate in
    let<*> astate, _int_addr2, (int2, hist2) = load_backing_int path location arg astate in
    let binop_addr = AbstractValue.mk_fresh () in
    let<+> astate, binop_addr =
      PulseArithmetic.eval_binop binop_addr Eq (AbstractValueOperand int1)
        (AbstractValueOperand int2) astate
    in
    PulseOperations.write_id ret_id (binop_addr, Hist.binop path Eq hist1 hist2) astate
    |> add_dependency_for_return (Var.of_id ret_id) binop_addr


  let int_val this : model =
   fun {path; location; ret= ret_id, _} astate ->
    let<*> astate, _int_addr1, (int_value, hist) = load_backing_int path location this astate in
    let ret_var = Var.of_id ret_id in
    PulseOperations.write_id ret_id (int_value, Hist.hist path hist) astate
    |> add_dependency_for_return ret_var int_value
    |> add_dependency_for_return ret_var (fst this)
    |> Basic.ok_continue


  let value_of init_value : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "Integer.valueOf" in
    let new_alloc = (AbstractValue.mk_fresh (), Hist.single_event path event) in
    let<+> astate = construct path new_alloc init_value event location astate in
    PulseOperations.write_id ret_id new_alloc astate
    |> add_dependency_for_return (Var.of_id ret_id) (fst new_alloc)
end

module Preconditions = struct
  (* Returning normally proves the checked argument was not null; the argument is returned. Shared
     by Guava's [Preconditions.checkNotNull] and HttpCore's [Args.notNull]. *)
  let check_not_null ~desc (address, hist) : model =
   fun {location; path; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    (* The check decides which paths go on, so record it like a branch on the argument. *)
    let astate =
      let entities =
        PulseOperations.entities_with_dependency
          (PulseOperations.entities_of_address address astate)
          astate
      in
      let guard =
        PulseGuard.mk_model_guard ~desc ~location ~timestamp:path.PulsePathContext.timestamp
          ~entities ~abstract_value:(Some address)
      in
      PulseAbductiveDomain.add_guard guard astate
    in
    let<+> astate = PulseArithmetic.prune_ne_null address astate in
    PulseOperations.write_id ret_id (address, Hist.add_event path event hist) astate
    |> add_dependency_for_return (Var.of_id ret_id) address


  let check_state_argument (address, _) : model =
   fun _ astate ->
    let<+> astate = PulseArithmetic.prune_positive address astate in
    astate
end

module WildcardType = struct
  (*non-parameter*)
  let pkg_name = "javax.lang.model.type"

  let class_name = "WildcardType"

  let is_empty_field = mk_java_field pkg_name class_name "__infer_model_backing_WildcardType_empty"

  let get_elem_is_empty path is_empty_val is_empty_expected_val event location ret_id astate =
    let not_found_val = AbstractValue.mk_fresh () in
    let* astate =
      PulseArithmetic.prune_binop ~negated:false Binop.Eq (AbstractValueOperand is_empty_val)
        (AbstractValueOperand is_empty_expected_val) astate
      >>= PulseArithmetic.and_eq_int not_found_val IntLit.zero
      >>= PulseArithmetic.and_eq_int is_empty_expected_val IntLit.one
    in
    let hist = Hist.single_event path event in
    let astate =
      PulseOperations.write_id ret_id (not_found_val, hist) astate
      |> add_dependency_for_return (Var.of_id ret_id) not_found_val
    in
    PulseOperations.invalidate path
      (StackAddress (Var.of_id ret_id, hist))
      location (ConstantDereference IntLit.zero)
      (not_found_val, Hist.single_event path event)
      astate


  let get ~desc elem : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<*> astate, elem_val =
      PulseOperations.eval_access path Read location elem Dereference astate
    in
    let<*> astate, _, (is_empty_val, _) = load_field path is_empty_field location elem_val astate in
    let true_val = AbstractValue.mk_fresh () in
    let astate1 =
      get_elem_is_empty path is_empty_val true_val event location ret_id astate
      |> Basic.map_continue
    in
    let found_val = AbstractValue.mk_fresh () in
    let astate2 = PulseArithmetic.and_positive found_val astate |> Basic.map_continue in
    [astate1; astate2]
end

module ThreadLocal = struct
  (*non-parameter*)
  let pkg_name = "java.lang"

  let class_name = "ThreadLocal"

  let is_empty_field = mk_java_field pkg_name class_name "__infer_model_backing_ThreadLocal_empty"

  let get_elem_is_empty path is_empty_val is_empty_expected_val event location ret_id astate =
    let not_found_val = AbstractValue.mk_fresh () in
    let* astate =
      PulseArithmetic.prune_binop ~negated:false Binop.Eq (AbstractValueOperand is_empty_val)
        (AbstractValueOperand is_empty_expected_val) astate
      >>= PulseArithmetic.and_eq_int not_found_val IntLit.zero
      >>= PulseArithmetic.and_eq_int is_empty_expected_val IntLit.one
    in
    let hist = Hist.single_event path event in
    let astate =
      PulseOperations.write_id ret_id (not_found_val, hist) astate
      |> add_dependency_for_return (Var.of_id ret_id) not_found_val
    in
    PulseOperations.invalidate path
      (StackAddress (Var.of_id ret_id, hist))
      location (ConstantDereference IntLit.zero)
      (not_found_val, Hist.single_event path event)
      astate


  let get ~desc elem : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<*> astate, elem_val =
      PulseOperations.eval_access path Read location elem Dereference astate
    in
    let<*> astate, _, (is_empty_val, _) = load_field path is_empty_field location elem_val astate in
    let true_val = AbstractValue.mk_fresh () in
    let astate1 =
      get_elem_is_empty path is_empty_val true_val event location ret_id astate
      |> Basic.map_continue
    in
    let found_val = AbstractValue.mk_fresh () in
    let astate2 = PulseArithmetic.and_positive found_val astate |> Basic.map_continue in
    [astate1; astate2]
end

module Graphics = struct
  (*non-parameter*)
  let pkg_name = "javax.swing"

  let class_name = "JComponent"

  let is_empty_field = mk_java_field pkg_name class_name "__infer_model_backing_JComponent_empty"

  let get_elem_is_empty path is_empty_val is_empty_expected_val event location ret_id astate =
    let not_found_val = AbstractValue.mk_fresh () in
    let* astate =
      PulseArithmetic.prune_binop ~negated:false Binop.Eq (AbstractValueOperand is_empty_val)
        (AbstractValueOperand is_empty_expected_val) astate
      >>= PulseArithmetic.and_eq_int not_found_val IntLit.zero
      >>= PulseArithmetic.and_eq_int is_empty_expected_val IntLit.one
    in
    let hist = Hist.single_event path event in
    let astate =
      PulseOperations.write_id ret_id (not_found_val, hist) astate
      |> add_dependency_for_return (Var.of_id ret_id) not_found_val
    in
    PulseOperations.invalidate path
      (StackAddress (Var.of_id ret_id, hist))
      location (ConstantDereference IntLit.zero)
      (not_found_val, Hist.single_event path event)
      astate


  let get ~desc elem : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<*> astate, elem_val =
      PulseOperations.eval_access path Read location elem Dereference astate
    in
    let<*> astate, _, (is_empty_val, _) = load_field path is_empty_field location elem_val astate in
    let true_val = AbstractValue.mk_fresh () in
    let astate1 =
      get_elem_is_empty path is_empty_val true_val event location ret_id astate
      |> Basic.map_continue
    in
    let found_val = AbstractValue.mk_fresh () in
    let astate2 = PulseArithmetic.and_positive found_val astate |> Basic.map_continue in
    [astate1; astate2]
end

module AtomicBoolean = struct
  let pkg_name = "java.util.concurrent.atomic"

  let class_name = "AtomicBoolean"

  let internal_bool = mk_java_field pkg_name class_name "__infer_model_backing_boolean"

  let construct path this_address init_value event location astate =
    let this = (AbstractValue.mk_fresh (), Hist.single_event path event) in
    let* astate, int_field =
      PulseOperations.eval_access path Write location this (FieldAccess internal_bool) astate
    in
    let* astate = PulseOperations.write_deref path location ~ref:int_field ~obj:init_value astate in
    PulseOperations.write_deref path location ~ref:this_address ~obj:this astate


  let init this_address init_value : model =
   fun {path; location} astate ->
    let event = Hist.call_event path location "AtomicBoolean.init" in
    let<+> astate = construct path this_address init_value event location astate in
    astate


  let update path bool new_val _new_val_hist event location _ret_id astate =
    let<*> astate, bool_val =
      PulseOperations.eval_access path Read location bool Dereference astate
    in
    let<*> astate' =
      write_field path internal_bool
        (new_val, Hist.single_event path event)
        ~ref:(Some bool) location bool_val astate
    in
    [Ok (Basic.continue astate')]


  let set bool (new_val, new_val_hist) : model =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "AtomicBoolean.set()" in
    update path bool new_val new_val_hist event location ret_id astate


  let load_backing_bool path location this astate =
    let* astate, obj = PulseOperations.eval_access path Read location this Dereference astate in
    load_field path internal_bool location obj astate


  let get this : model =
   fun {path; location; ret= ret_id, _} astate ->
    let<*> astate, _bool_addr, (bool_value, hist) = load_backing_bool path location this astate in
    PulseOperations.write_id ret_id (bool_value, Hist.hist path hist) astate
    |> add_dependency_for_return (Var.of_id ret_id) bool_value
    |> Basic.ok_continue
end

let non_static_method name1 (_, procname) name2 =
  (not (Procname.is_java_static_method procname)) && String.equal name1 name2


let matchers : matcher list =
  let open ProcnameDispatcher.Call in
  let pushback_modeled =
    StringSet.of_list
      ["add"; "addAll"; "append"; "delete"; "remove"; "replace"; "poll"; "put"; "putAll"]
  in
  let map_context_tenv f (x, _) = f x in
  [ +BuiltinDecl.(match_builtin __java_throw) <>--> throw
  ; +BuiltinDecl.(match_builtin __unwrap_exception)
    <>$ capt_arg_payload
    $--> Basic.id_first_arg ~desc:"unwrap_exception"
  ; +BuiltinDecl.(match_builtin __set_file_attribute) <>$ any_arg $--> Basic.skip
  ; +BuiltinDecl.(match_builtin __set_mem_attribute) <>$ any_arg $--> Basic.skip
  ; +map_context_tenv
       (PatternMatch.Java.implements_one_of
          ["java.io.FileInputStream"; "java.io.FileOutputStream"] )
    &:: "<init>" <>$ capt_arg_payload
    $+...$--> Resource.allocate ~exn_class_name:"java.io.FileNotFoundException"
  ; +map_context_tenv
       (PatternMatch.Java.implements_one_of
          [ "java.io.ObjectInputStream"
          ; "java.io.ObjectOutputStream"
          ; "java.util.jar.JarInputStream"
          ; "java.util.jar.JarOutputStream"
          ; "java.util.zip.GZIPInputStream"
          ; "java.util.zip.GZIPOutputStream" ] )
    &:: "<init>" <>$ capt_arg_payload $+ capt_arg_payload
    $+...$--> Resource.allocate_with_delegation ~exn_class_name:"java.io.IOException" ()
  ; +map_context_tenv (* <init> that does not throw exceptions *)
       (PatternMatch.Java.implements_one_of
          [ "java.io.BufferedInputStream"
          ; "java.io.BufferedOutputStream"
          ; "java.io.DataInputStream"
          ; "java.io.DataOutputStream"
          ; "java.io.FilterInputStream"
          ; "java.io.FilterOutputStream"
          ; "java.io.PushbackInputStream"
          ; "java.io.Reader"
          ; "java.io.Writer"
          ; "java.security.DigestInputStream"
          ; "java.security.DigestOutputStream"
          ; "java.util.Scanner"
          ; "java.util.zip.CheckedInputStream"
          ; "java.util.zip.CheckedOutputStream"
          ; "java.util.zip.DeflaterInputStream"
          ; "java.util.zip.DeflaterOutputStream"
          ; "java.util.zip.InflaterInputStream"
          ; "java.util.zip.InflaterOutputStream"
          ; "javax.crypto.CipherInputStream"
          ; "javax.crypto.CipherOutputStream" ] )
    &:: "<init>" <>$ capt_arg_payload $+ capt_arg_payload
    $+...$--> Resource.allocate_with_delegation ()
  ; +map_context_tenv (PatternMatch.Java.implements "java.io.OutputStream")
    &::+ non_static_method "write" <>$ any_arg
    $+...$--> Resource.use ~exn_class_name:"java.io.IOException"
  ; +map_context_tenv (PatternMatch.Java.implements "java.io.OutputStream")
    &:: "flush" <>$ any_arg
    $+...$--> Resource.use ~exn_class_name:"java.io.IOException"
  ; +map_context_tenv (PatternMatch.Java.implements "java.io.InputStream")
    &::+ (fun _ proc_name_str ->
           StringSet.mem proc_name_str
             Resource.inputstream_resource_usage_modeled_throws_IOException )
    <>$ any_arg
    $+...$--> Resource.use ~exn_class_name:"java.io.IOException"
  ; +map_context_tenv (PatternMatch.Java.implements "java.io.InputStream")
    &::+ (fun _ proc_name_str ->
           StringSet.mem proc_name_str Resource.inputstream_resource_usage_modeled_do_not_throws )
    <>$ any_arg $+...$--> Basic.skip
  ; +map_context_tenv (PatternMatch.Java.implements "java.io.Reader")
    &::+ (fun _ proc_name_str ->
           StringSet.mem proc_name_str Resource.reader_resource_usage_modeled_throws_IOException )
    <>$ any_arg
    $+...$--> Resource.use ~exn_class_name:"java.io.IOException"
  ; +map_context_tenv (PatternMatch.Java.implements "java.io.Reader")
    &::+ (fun _ proc_name_str ->
           StringSet.mem proc_name_str Resource.reader_resource_usage_modeled_do_not_throws )
    <>$ any_arg $+...$--> Basic.skip
  ; +map_context_tenv (PatternMatch.Java.implements "java.io.Writer")
    &::+ (fun _ proc_name_str -> StringSet.mem proc_name_str Resource.writer_resource_usage_modeled)
    <>$ any_arg
    $+...$--> Resource.use ~exn_class_name:"java.io.IOException"
  ; +map_context_tenv (PatternMatch.Java.implements "java.io.Writer")
    &:: "append" <>$ capt_arg_payload $+...$--> Resource.writer_append
  ; +map_context_tenv (PatternMatch.Java.implements "java.io.Closeable")
    &:: "close" <>$ capt_arg_payload $--> Resource.release
  ; +map_context_tenv (PatternMatch.Java.implements "com.google.common.io.Closeables")
    &:: "close" <>$ capt_arg_payload $+...$--> Resource.release
  ; +map_context_tenv (PatternMatch.Java.implements "com.google.common.io.Closeables")
    &:: "closeQuietly" <>$ capt_arg_payload $+...$--> Resource.release
  ; +map_context_tenv (PatternMatch.Java.implements "java.util.zip.DeflaterOutputStream")
    &:: "finish" <>$ capt_arg_payload $+...$--> Resource.release_this_only
  ; +map_context_tenv (PatternMatch.Java.implements_lang "Object")
    &:: "clone" $ capt_arg_payload $--> Object.clone
  ; +map_context_tenv PatternMatch.Java.implements_arrays
    &:: "asList" <>$ capt_arg_payload
    $--> Arrays.as_list ~desc:"Arrays.asList"
  ; ( +map_context_tenv (PatternMatch.Java.implements_lang "System")
    &:: "arraycopy" $ capt_arg_payload $+ any_arg $+ capt_arg_payload
    $+...$--> fun src dest -> Basic.shallow_copy_model "System.arraycopy" dest src )
  ; +map_context_tenv (PatternMatch.Java.implements_lang "System") &:: "exit" <>--> Basic.early_exit
  ; +map_context_tenv PatternMatch.Java.implements_collection
    &:: "<init>" <>$ capt_arg_payload
    $--> Collection.init ~desc:"Collection.init()"
  ; +map_context_tenv PatternMatch.Java.implements_collection
    &:: "add" <>$ capt_arg_payload $+ capt_arg_payload
    $--> Collection.add ~desc:"Collection.add"
  ; +map_context_tenv PatternMatch.Java.implements_list
    &:: "add" <>$ capt_arg_payload $+ any_arg $+ capt_arg_payload
    $--> Collection.add ~desc:"Collection.add()"
  ; +map_context_tenv PatternMatch.Java.implements_list
    &:: "addAll"
    &++> Collection.add_all ~desc:"Collection.addAll(Collection)"
  ; +map_context_tenv PatternMatch.Java.implements_collection
    &:: "remove"
    &++> Collection.remove ~desc:"Collection.remove"
  ; +map_context_tenv PatternMatch.Java.implements_collection
    &:: "isEmpty" <>$ capt_arg_payload
    $--> Collection.is_empty ~desc:"Collection.isEmpty()"
  ; +map_context_tenv PatternMatch.Java.implements_collection
    &:: "clear" <>$ capt_arg_payload
    $--> Collection.clear ~desc:"Collection.clear()"
  ; +map_context_tenv PatternMatch.Java.implements_collection
    &::+ (fun _ proc_name_str -> StringSet.mem proc_name_str pushback_modeled)
    <>$ capt_arg_payload $+...$--> Cplusplus.Vector.push_back
  ; +map_context_tenv PatternMatch.Java.implements_map
    &:: "<init>" <>$ capt_arg_payload $--> Map.init ~desc:"Map.init()"
  ; +map_context_tenv PatternMatch.Java.implements_map
    &:: "put" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload
    $--> Map.put ~desc:"Map.put()"
  ; +map_context_tenv PatternMatch.Java.implements_map
    &:: "remove" &++> Map.remove ~desc:"Map.remove()"
  ; +map_context_tenv PatternMatch.Java.implements_map
    &:: "get" <>$ capt_arg_payload $+ capt_arg_payload $--> Map.get ~desc:"Map.get()"
  ; +map_context_tenv PatternMatch.Java.implements_map
    &:: "containsKey" <>$ capt_arg_payload $+ capt_arg_payload
    $--> Map.get ~desc:"Map.containsKey()"
  ; +map_context_tenv PatternMatch.Java.implements_map
    &:: "isEmpty" <>$ capt_arg_payload
    $--> Map.is_empty ~desc:"Map.isEmpty()"
  ; +map_context_tenv PatternMatch.Java.implements_map
    &:: "clear" <>$ capt_arg_payload $--> Map.clear ~desc:"Map.clear()"
  ; +map_context_tenv PatternMatch.Java.implements_queue
    &::+ (fun _ proc_name_str -> StringSet.mem proc_name_str pushback_modeled)
    <>$ capt_arg_payload $+...$--> Cplusplus.Vector.push_back
  ; +map_context_tenv (PatternMatch.Java.implements_lang "StringBuilder")
    &::+ (fun _ proc_name_str -> StringSet.mem proc_name_str pushback_modeled)
    <>$ capt_arg_payload $+...$--> Cplusplus.Vector.push_back
  ; +map_context_tenv (PatternMatch.Java.implements_lang "StringBuilder")
    &:: "setLength" <>$ capt_arg_payload
    $+...$--> Cplusplus.Vector.invalidate_references ShrinkToFit
  ; +map_context_tenv (PatternMatch.Java.implements_lang "String")
    &::+ (fun _ proc_name_str -> StringSet.mem proc_name_str pushback_modeled)
    <>$ capt_arg_payload $+...$--> Cplusplus.Vector.push_back
  ; +map_context_tenv (PatternMatch.Java.implements_lang "Integer")
    &:: "<init>" $ capt_arg_payload $+ capt_arg_payload $--> Integer.init
  ; +map_context_tenv (PatternMatch.Java.implements_lang "Integer")
    &:: "equals" $ capt_arg_payload $+ capt_arg_payload $--> Integer.equals
  ; +map_context_tenv (PatternMatch.Java.implements_lang "Integer")
    &:: "intValue" <>$ capt_arg_payload $--> Integer.int_val
  ; +map_context_tenv (PatternMatch.Java.implements_lang "Integer")
    &:: "valueOf" <>$ capt_arg_payload $--> Integer.value_of
  ; +map_context_tenv (PatternMatch.Java.implements_google "common.base.Preconditions")
    &:: "checkNotNull" $ capt_arg_payload
    $+...$--> Preconditions.check_not_null ~desc:"Preconditions.checkNotNull"
  ; +map_context_tenv (PatternMatch.Java.implements "org.apache.hc.core5.util.Args")
    &:: "notNull" $ capt_arg_payload
    $+...$--> Preconditions.check_not_null ~desc:"Args.notNull"
  ; +map_context_tenv (PatternMatch.Java.implements_google "common.base.Preconditions")
    &:: "checkState" $ capt_arg_payload $+...$--> Preconditions.check_state_argument
  ; +map_context_tenv (PatternMatch.Java.implements_google "common.base.Preconditions")
    &:: "checkArgument" $ capt_arg_payload $+...$--> Preconditions.check_state_argument
  ; +map_context_tenv PatternMatch.Java.implements_iterator
    &:: "remove" <>$ capt_arg_payload $+...$--> Iterator.remove ~desc:"remove"
  ; +map_context_tenv PatternMatch.Java.implements_map
    &:: "putAll" <>$ capt_arg_payload $+...$--> Cplusplus.Vector.push_back
  ; -"std" &:: "vector" &:: "reserve" <>$ capt_arg_payload $+...$--> Cplusplus.Vector.reserve
  ; -"std" &:: "vector" &:: "size" &--> Basic.nondet ~desc:"std::vector::size"
  ; +map_context_tenv PatternMatch.Java.implements_collection
    &:: "get" <>$ capt_arg_payload $+ capt_arg_payload
    $--> Cplusplus.Vector.at ~desc:"Collection.get()"
  ; +map_context_tenv PatternMatch.Java.implements_list
    &:: "set" <>$ capt_arg_payload $+ any_arg $+ capt_arg_payload $--> Collection.set
  ; +map_context_tenv PatternMatch.Java.implements_iterator
    &:: "hasNext"
    &--> Basic.nondet ~desc:"Iterator.hasNext()"
  ; +map_context_tenv PatternMatch.Java.implements_enumeration
    &:: "hasMoreElements"
    &--> Basic.nondet ~desc:"Enumeration.hasMoreElements()"
  ; +map_context_tenv (PatternMatch.Java.implements_lang "Object")
    &:: "equals"
    &--> Basic.nondet ~desc:"Object.equals"
  ; +map_context_tenv (PatternMatch.Java.implements_lang "Iterable")
    &:: "iterator" <>$ capt_arg_payload
    $+...$--> Iterator.constructor ~desc:"Iterable.iterator"
  ; +map_context_tenv PatternMatch.Java.implements_iterator
    &:: "next" <>$ capt_arg_payload
    $!--> CollectionIterator.next ~desc:"Iterator.next()"
  ; +map_context_tenv (PatternMatch.Java.implements_lang "ThreadLocal")
    &:: "get" <>$ capt_arg_payload
    $--> ThreadLocal.get ~desc:"ThreadLocal.get()"
  ; +map_context_tenv (PatternMatch.Java.implements "javax.lang.model.type.WildcardType")
    &:: "getExtendsBound" <>$ capt_arg_payload
    $--> WildcardType.get ~desc:"WildcardType.getExtendsBound()"
  ; +map_context_tenv (PatternMatch.Java.implements "javax.swing.JComponent")
    &:: "getGraphics" <>$ capt_arg_payload
    $--> Graphics.get ~desc:"JComponent.getGraphics()"
  ; +map_context_tenv (PatternMatch.Java.implements "java.util.concurrent.atomic.AtomicBoolean")
    &:: "<init>" <>$ capt_arg_payload $+ capt_arg_payload $--> AtomicBoolean.init
  ; +map_context_tenv (PatternMatch.Java.implements "java.util.concurrent.atomic.AtomicBoolean")
    &:: "set" <>$ capt_arg_payload $+ capt_arg_payload $--> AtomicBoolean.set
  ; +map_context_tenv (PatternMatch.Java.implements "java.util.concurrent.atomic.AtomicBoolean")
    &:: "get" <>$ capt_arg_payload $--> AtomicBoolean.get
  ; +BuiltinDecl.(match_builtin __instanceof) <>$ capt_arg_payload $+ capt_exp $--> instance_of
  ; ( +map_context_tenv PatternMatch.Java.implements_enumeration
    &:: "nextElement" <>$ capt_arg_payload
    $!--> fun x ->
    Cplusplus.Vector.at ~desc:"Enumeration.nextElement" x (AbstractValue.mk_fresh (), []) ) ]

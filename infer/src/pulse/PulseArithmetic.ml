(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
module AbductiveDomain = PulseAbductiveDomain
module AccessResult = PulseAccessResult
module BaseDomain = PulseBaseDomain
module BaseMemory = PulseBaseMemory

let map_path_condition_common ~f astate =
  let phi, new_eqs = f astate.AbductiveDomain.path_condition in
  let astate = AbductiveDomain.set_path_condition phi astate in
  let result =
    AbductiveDomain.incorporate_new_eqs new_eqs astate |> AccessResult.of_abductive_result
  in
  (result, new_eqs)


let map_path_condition ~f astate = map_path_condition_common ~f astate |> fst

let map_path_condition_with_ret ~f astate ret =
  let result, new_eqs = map_path_condition_common ~f astate in
  PulseResult.map result ~f:(fun result ->
      (result, AbductiveDomain.incorporate_new_eqs_on_val new_eqs ret) )


let map_path_condition_only_set ~f astate =
  let phi, _ = f astate.AbductiveDomain.path_condition in
  AbductiveDomain.set_path_condition phi astate


let and_nonnegative v astate =
  map_path_condition astate ~f:(fun phi -> PathCondition.and_nonnegative v phi)


let and_positive v astate =
  map_path_condition astate ~f:(fun phi -> PathCondition.and_positive v phi)


let and_eq_int v i astate =
  map_path_condition astate ~f:(fun phi -> PathCondition.and_eq_int v i phi)


let and_eq_const v c astate =
  map_path_condition astate ~f:(fun phi -> PathCondition.and_eq_const v c phi)


let and_neq_null v astate =
  map_path_condition_only_set astate ~f:(fun phi -> PathCondition.and_neq_null v phi)


type operand = PathCondition.operand =
  | AbstractValueOperand of AbstractValue.t
  | ConstOperand of Const.t
  | FunctionApplicationOperand of {f: PulseFormula.function_symbol; actuals: AbstractValue.t list}

let and_equal lhs rhs astate =
  map_path_condition astate ~f:(fun phi -> PathCondition.and_equal lhs rhs phi)


let eval_binop ret_addr binop lhs rhs astate =
  map_path_condition_with_ret astate ret_addr ~f:(fun phi ->
      PathCondition.eval_binop ret_addr binop lhs rhs phi )


let eval_binop_av ret_addr binop lhs rhs astate =
  map_path_condition_with_ret astate ret_addr ~f:(fun phi ->
      PathCondition.eval_binop_av ret_addr binop lhs rhs phi )


let eval_unop ret_addr unop operand astate =
  map_path_condition_with_ret astate ret_addr ~f:(fun phi ->
      PathCondition.eval_unop ret_addr unop operand phi )


let prune_binop ~negated binop lhs rhs astate =
  map_path_condition astate ~f:(fun phi -> PathCondition.prune_binop ~negated binop lhs rhs phi)


let literal_zero = ConstOperand (Cint IntLit.zero)

let prune_eq_zero v astate =
  prune_binop ~negated:false Eq (AbstractValueOperand v) literal_zero astate


let is_unsat_cheap astate = PathCondition.is_unsat_cheap astate.AbductiveDomain.path_condition

(* A variable, a field or an array element, as opposed to the object stored there. *)
let is_storage v ({post; pre} : AbductiveDomain.t) =
  let is_edge_to_v (access : BaseMemory.Access.t) (address, _) =
    match access with
    | FieldAccess _ | ArrayAccess _ ->
        AbstractValue.equal v address
    | TakeAddress | Dereference ->
        false
  in
  let holds heap =
    BaseMemory.exists
      (fun _ edges ->
        BaseMemory.Edges.exists edges ~f:(fun (access, target) -> is_edge_to_v access target) )
      heap
  in
  let is_variable stack =
    (* the stack also maps temporaries, but directly to the object *)
    PulseBaseStack.exists
      (fun var (address, _) -> Var.is_pvar var && AbstractValue.equal v address)
      stack
  in
  is_variable (post :> BaseDomain.t).stack
  || holds (post :> BaseDomain.t).heap || holds (pre :> BaseDomain.t).heap


let is_this v astate =
  AbductiveDomain.Stack.fold
    (fun var (stack_address, _) found ->
      match var with
      | Var.ProgramVar pvar when Pvar.is_this pvar ->
          AbductiveDomain.Memory.find_edge_opt stack_address Dereference astate
          |> Option.exists ~f:(fun (this, _) -> AbstractValue.equal v this)
      | _ ->
          found )
    astate false


(* Java code loads only variables, fields and array elements. Dereferencing an object is what a
   model does to read its content (e.g. [ThreadLocal.get]), and that content is not a reference. *)
let is_object_content v ({post; pre} as astate : AbductiveDomain.t) =
  let is_deref_of_object src (access : BaseMemory.Access.t) (target, _) =
    match access with
    | Dereference ->
        AbstractValue.equal v target && not (is_storage src astate)
    | FieldAccess _ | ArrayAccess _ | TakeAddress ->
        false
  in
  let reads_object heap =
    BaseMemory.exists
      (fun src edges ->
        BaseMemory.Edges.exists edges ~f:(fun (access, target) ->
            is_deref_of_object src access target ) )
      heap
  in
  Language.curr_language_is Java
  && (reads_object (post :> BaseDomain.t).heap || reads_object (pre :> BaseDomain.t).heap)


let assume_null v astate =
  if is_storage v astate || is_this v astate || is_object_content v astate then None
  else
    (* compare with null, not with the integer 0, so that the summary says the object is null *)
    prune_binop ~negated:false Eq (AbstractValueOperand v) (ConstOperand (Cint IntLit.null)) astate
    |> PulseResult.ok
    |> Option.filter ~f:(fun astate -> not (is_unsat_cheap astate))


let prune_positive v astate =
  prune_binop ~negated:false Gt (AbstractValueOperand v) literal_zero astate


(* Compare with null, not with the integer 0, so that the summary says the object is not null
   ([!=null]) rather than giving it an integer range ([>=1]). *)
let prune_ne_null v astate =
  prune_binop ~negated:false Ne (AbstractValueOperand v) (ConstOperand (Cint IntLit.null)) astate


let is_known_zero astate v = PathCondition.is_known_zero astate.AbductiveDomain.path_condition v

let has_no_assumptions astate =
  PathCondition.has_no_assumptions astate.AbductiveDomain.path_condition


let and_is_int v astate = map_path_condition astate ~f:(fun phi -> PathCondition.and_is_int v phi)

let and_equal_instanceof v1 v2 t astate =
  map_path_condition astate ~f:(fun phi -> PathCondition.and_eq_instanceof v1 v2 t phi)

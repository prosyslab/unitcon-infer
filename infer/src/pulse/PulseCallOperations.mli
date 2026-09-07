(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

type t = AbductiveDomain.t

val call :
     Tenv.t
  -> PathContext.t
  -> caller_proc_desc:Procdesc.t
  -> callee_data:(Procdesc.t * PulseSummary.t) option
  -> Location.t
  -> Procname.t
  -> ret:Ident.t * Typ.t
  -> actuals:((AbstractValue.t * ValueHistory.t) * Typ.t) list
  -> formals_opt:(Pvar.t * Typ.t) list option
  -> call_kind:PulseOperations.call_kind
  -> t
  -> ExecutionDomain.t AccessResult.t list * PulseInterproc.contradiction option
(** perform an interprocedural call: apply the summary for the call proc name passed as argument if
    it exists *)

val unknown_call :
     PathContext.t
  -> Location.t
  -> CallEvent.t
  -> Procname.t option
  -> ret:Ident.t * Typ.t
  -> actuals:((AbstractValue.t * ValueHistory.t) * Typ.t) list
  -> formals_opt:(Pvar.t * Typ.t) list option
  -> t
  -> t AccessResult.t
(** performs a call to a function with no summary by optimistically havoc'ing the by-ref actuals and
    the return value as appropriate *)

val conservatively_initialize_args : AbstractValue.t list -> t -> t

val add_operation_for_receiver :
     Location.t
  -> CallEvent.t
  -> Procname.t option
  -> ((AbstractValue.t * ValueHistory.t) * Typ.t) list
  -> t
  -> t
(** record that the given call was invoked with the first actual (assumed to be the receiver of a
    Java instance method call) as receiver, so that bottom-up summary composition can tell callers
    which operations were applied to a given field, not just whether it was written to *)

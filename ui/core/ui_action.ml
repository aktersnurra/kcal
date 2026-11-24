type kind = Safe | Destructive
type state = Idle | Confirming of int | Pending | Failed of string

(* [confirmations] counts every confirmation this control has asked for, so
   each gets a number no earlier timeout carries. *)
type t = { state : state; confirmations : int }

let idle = { state = Idle; confirmations = 0 }
let state control = control.state

type effect_ = Call | Expire_confirmation_later of int | Nothing

let press kind control =
  match (control.state, kind) with
  | Pending, _ -> (control, Nothing)
  | Confirming _, _ | (Idle | Failed _), Safe ->
      ({ control with state = Pending }, Call)
  | (Idle | Failed _), Destructive ->
      let number = control.confirmations + 1 in
      ( { state = Confirming number; confirmations = number },
        Expire_confirmation_later number )

let confirmation_expired number control =
  match control.state with
  | Confirming waiting when waiting = number -> { control with state = Idle }
  | _ -> control

let succeeded control =
  match control.state with
  | Pending -> { control with state = Idle }
  | _ -> control

let failed message control =
  match control.state with
  | Pending -> { control with state = Failed message }
  | _ -> control

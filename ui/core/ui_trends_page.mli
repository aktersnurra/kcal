(** The Trends page's behaviour, without effects. Daily series are read-only;
    weigh-ins can be deleted in edit mode. *)

type tag = Remove_weigh_in of string
type phase = Waiting | Showing of Ui_trends.t | Unavailable of string

type model = {
  phase : phase;
  editing : bool;
  removals : (string * Ui_action.t) list;
}

type msg =
  | Host of tag Ui_session.event
  | Toggle_editing
  | Press_remove of string
  | Removal_confirmation_expired of string * int

type effect_ =
  | Call_tool of tag * string * Yojson.Safe.t
  | Tell_model of string
  | After of int * msg

val confirmation_ms : int
val init : model
val update : model -> msg -> model * effect_ list
val removal : model -> string -> Ui_action.t

val busy : model -> bool
(** A removal is waiting for the server; other removals wait for it. *)

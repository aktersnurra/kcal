(** The Weight page's behaviour, without effects: the weigh-ins from
    [query_weights], which can be deleted in edit mode. *)

type tag = Remove_weigh_in of string

type phase =
  | Waiting
  | Showing of Ui_weight.weigh_in list
  | Unavailable of string

type model = {
  phase : phase;
  target_kg : float option;  (** The goal's target weight, if set. *)
  editing : bool;
  show_all : bool;  (** Every weigh-in listed, not only the latest. *)
  removals : (string * Ui_action.t) list;
}

type msg =
  | Host of tag Ui_session.event
  | Toggle_editing
  | Toggle_show_all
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

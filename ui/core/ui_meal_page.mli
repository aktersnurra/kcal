(** The meal card's behaviour, without effects: [update] returns what the page
    must do. One action runs at a time, since each answer replaces the whole
    meal. *)

type tag = Remove_item of string | Delete_meal

type phase =
  | Waiting
  | Showing of Ui_meal.meal
  | Deleted of Ui_meal.meal
  | Unavailable of string  (** The tool failed or its result is unreadable. *)

type model = {
  phase : phase;
  editing : bool;
  removals : (string * Ui_action.t) list;  (** By item id; absent is idle. *)
  deletion : Ui_action.t;
}

type msg =
  | Host of tag Ui_session.event
  | Toggle_editing
  | Press_remove of string
  | Press_delete
  | Removal_confirmation_expired of string * int
  | Deletion_confirmation_expired of int

type effect_ =
  | Call_tool of tag * string * Yojson.Safe.t
  | Tell_model of string
  | After of int * msg  (** Send [msg] after this many milliseconds. *)

val confirmation_ms : int
val init : model
val update : model -> msg -> model * effect_ list
val removal : model -> string -> Ui_action.t

val busy : model -> bool
(** An action is pending, so every other control is disabled. *)

val can_remove_items : Ui_meal.meal -> bool
(** A meal keeps at least one item: the last one goes with the meal. *)

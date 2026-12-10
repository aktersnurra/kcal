(** The meal card's behaviour, without effects: [update] returns what the page
    must do. One action runs at a time, since each answer replaces the whole
    meal. *)

type tag = Remove_item of string | Delete_meal | Reload

type phase =
  | Waiting
  | Showing of Ui_meal.meal
  | Deleted of Ui_meal.meal
  | Unavailable of string  (** The tool failed or its result is unreadable. *)

type model = {
  phase : phase;
  editing : bool;
  show_all : bool;  (** Every item listed, not only the first {!shown_items}. *)
  removals : (string * Ui_action.t) list;  (** By item id; absent is idle. *)
  deletion : Ui_action.t;
  refreshes : Ui_session.app_call list;
      (** The model's [refresh] calls waiting for the meal to be read again. *)
}

type msg =
  | Host of tag Ui_session.event
  | Toggle_editing
  | Toggle_show_all
  | Press_remove of string
  | Press_delete
  | Removal_confirmation_expired of string * int
  | Deletion_confirmation_expired of int

(** Send [msg] after this many milliseconds. *)
type effect_ =
  | Call_tool of tag * string * Yojson.Safe.t
  | Tell_model of string
  | After of int * msg
  | Answer of { call : Ui_session.app_call; text : string; is_error : bool }
  | Offer_tools of Ui_session.app_tool list
      (** Replace the tools the card offers the model. *)
(** Reply to the model's call to the card's tool. *)

val shown_items : int
(** Items listed before "+ N more". *)

val confirmation_ms : int

val refresh_tool : Ui_session.app_tool
(** The tool the card offers the model: read the meal again and show it. *)

val refresh_tool_for : Ui_meal.meal -> Ui_session.app_tool
(** {!refresh_tool} naming the meal the card shows, so the model can tell cards
    apart. *)

val missing_meal : string
(** get_meal's error text for a meal that no longer exists. *)

val init : model
val update : model -> msg -> model * effect_ list
val removal : model -> string -> Ui_action.t

val busy : model -> bool
(** An action is pending, so every other control is disabled. *)

val can_remove_items : Ui_meal.meal -> bool
(** A meal keeps at least one item: the last one goes with the meal. *)

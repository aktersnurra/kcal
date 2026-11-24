(** The Today page's behaviour, without effects. *)

type tag = Record_weight
type phase = Waiting | Showing of Ui_today.t | Unavailable of string

type logged = { id : string; weight_kg : float; measured_at : float }
(** A weight the user logged on this page, newer than the context's. *)

type model = {
  phase : phase;
  clock : float option;  (** The browser's clock, once it has ticked. *)
  weight_input : string;
  input_error : string option;
  recording : Ui_action.t;
  logged : logged option;
}

type msg =
  | Host of tag Ui_session.event
  | Tick of float  (** The browser's clock, in Unix seconds. *)
  | Weight_input of string
  | Submit_weight

type effect_ =
  | Call_tool of tag * string * Yojson.Safe.t
  | Tell_model of string
  | Tick_after of int  (** Send [Tick] with the clock after this many ms. *)

val tick_ms : int
val init : model
val update : model -> msg -> model * effect_ list

val now : model -> Ui_today.t -> float
(** The browser's clock, or the context's own time before the first tick. *)

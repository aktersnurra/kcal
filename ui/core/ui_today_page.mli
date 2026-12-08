(** The Today page's behaviour, without effects: it shows the day and keeps the
    eating window's countdown current. Opened by [record_meal], it loads the day
    itself and shows the meal as just logged. *)

type tag = Load_day
type phase = Waiting | Showing of Ui_today.t | Unavailable of string

type model = {
  phase : phase;
  logged : Ui_meal.meal option;  (** The meal the page was opened for. *)
  clock : float option;  (** The browser's clock, once it has ticked. *)
}

type msg =
  | Host of tag Ui_session.event
  | Tick of float  (** The browser's clock, in Unix seconds. *)

type effect_ =
  | Tick_after of int  (** Send [Tick] with the clock after this many ms. *)
  | Call_tool of tag * string * Yojson.Safe.t

val tick_ms : int
val init : model
val update : model -> msg -> model * effect_ list

val now : model -> Ui_today.t -> float
(** The browser's clock, or the context's own time before the first tick. *)

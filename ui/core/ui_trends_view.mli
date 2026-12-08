(** Text and chart geometry for the Trends page. Charts are drawn in a
    {!Ui_chart.plot_width} wide box whose height each chart gives. *)

val date_label : string -> string
(** ["2026-11-30"] is ["30 Nov"]. *)

val range_label : from_date:string -> to_date:string -> string
(** ["30 Nov – 6 Dec"], or one date when both are the same. *)

val average_kcal : Ui_trends.day list -> string option
(** ["2 083"], the mean over the logged days; [None] when none is logged. *)

type gap = { kcal : string; over : bool }

val target_gap : Ui_trends.day list -> gap option
(** How far the logged days ran from their own targets on average, ["60"] under
    or ["140"] over; [None] without a logged day that has a target. *)

type bar = {
  x : float;  (** Left edge. *)
  width : float;
  track_top : float option;
      (** The day's target: a shaded track runs from here to the bottom. *)
  fill_top : float option;
      (** What was eaten, filling up from the bottom; [None] when not logged. *)
  over_target : bool;  (** The fill runs on past the track's top. *)
}

type calorie_chart = {
  height : float;
  top_kcal : int;  (** The value at the top edge; the bottom edge is 0. *)
  gridlines : (int * float) list;
      (** Round values above 0 and their heights. *)
  bars : bar list;
      (** One per day that is logged or has a target, 60% of its slot and at
          most 48 wide. *)
}

val calorie_chart : Ui_trends.day list -> calorie_chart option
(** [None] when no day is logged. *)

val axis_labels : Ui_trends.day list -> (float * string * bool) list
(** Labels under the days' centres, with whether the day is logged: weekday
    initials for a week or less, else the first, middle and last dates. *)

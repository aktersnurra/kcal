(** Text and chart geometry for the Trends page. Charts are drawn in a
    [plot_width] wide box whose height each chart gives. *)

val date_label : string -> string
(** ["2026-11-30"] is ["30 Nov"]. *)

val range_label : from_date:string -> to_date:string -> string
(** ["30 Nov – 6 Dec"], or one date when both are the same. *)

val days_headline : Ui_trends.day list -> string
(** ["avg 2050 kcal"] over the logged days, or ["Nothing logged"]. *)

val days_subline : Ui_trends.day list -> string
(** ["6 of 7 days logged · 4 at or under target"]. *)

val weights_headline : Ui_trends.weigh_in list -> string
(** The latest weight, or ["No weigh-ins"]. *)

val weights_subline : Ui_trends.weigh_in list -> string
(** ["−1.8 kg across 7 weigh-ins"]. *)

val source_label : string -> string
(** ["Withings"], ["Manual"]. *)

val deleted_weigh_in_context : Ui_trends.weigh_in -> string
(** What the model is told after the user deleted a weigh-in. *)

val plot_width : float

type bar = {
  x : float;
  y : float;
  width : float;
  height : float;
  over_target : bool;
}

type tick = { x1 : float; x2 : float; y : float }

type calorie_chart = {
  height : float;
  top_kcal : int;  (** The value at the top edge; the bottom edge is 0. *)
  bars : bar list;  (** One per logged day. *)
  targets : tick list;  (** One per day with a target. *)
}

val calorie_chart : Ui_trends.day list -> calorie_chart option
(** [None] when no day is logged. *)

type weight_chart = {
  height : float;
  low_kg : float;  (** The value at the bottom edge. *)
  high_kg : float;  (** The value at the top edge. *)
  points : (float * float) list;  (** Oldest first. *)
}

val day_weight_chart : Ui_trends.day list -> weight_chart option
(** Daily mean weights, each under its day's bar; [None] without any. *)

val weigh_in_chart : Ui_trends.weigh_in list -> weight_chart option
(** Weigh-ins placed by time; [None] without any. *)

val line_path : (float * float) list -> string
(** An SVG path through the points. *)

val dot_path : (float * float) list -> string
(** An SVG path of zero-length segments: with round caps, a dot per point. *)

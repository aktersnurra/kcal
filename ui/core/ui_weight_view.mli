(** Text and chart geometry for the Weight page. Weigh-ins come oldest first. *)

val trend : Ui_weight.weigh_in list -> (float * float) list
(** A 7-day moving average through the weigh-ins, starting from the mean of the
    first three: (time, kg) at each one. *)

val change : Ui_weight.weigh_in list -> float option
(** The last weigh-in less the first; [None] for fewer than two. *)

type heading = Toward | Away

val heading : target:float -> Ui_weight.weigh_in list -> heading option
(** Whether the last weigh-in is nearer [target] than the first; [None] for
    fewer than two, or as far as before. *)

val shown_rows : int
(** Rows listed before "Show all". *)

val visible :
  show_all:bool -> Ui_weight.weigh_in list -> Ui_weight.weigh_in list
(** The rows to list, newest first: the latest {!shown_rows}, or all of them. *)

val source_note : string -> string option
(** ["Withings"] for a weigh-in from the scale; manual ones need no note. *)

val deleted_context : Ui_weight.weigh_in -> string
(** What the model is told after the user deleted a weigh-in. *)

val chart : Ui_weight.weigh_in list -> Ui_chart.weight_chart option
(** Weigh-ins as dots placed by time, joined while there are few and with the
    {!trend} through them from ten on; [None] without any. *)

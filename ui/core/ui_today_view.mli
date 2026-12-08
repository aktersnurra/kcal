(** Text for the Today page. *)

type hero = {
  figure : string;  (** ["1 100"] *)
  unit_ : string;  (** ["kcal left"], ["kcal"] or ["kcal eaten"] *)
  flag : string option;  (** ["over"] when past the target. *)
}

val hero : Ui_today.intake -> hero
(** The day's one figure: what is left, how far over, or without a target what
    was eaten. *)

val intake_aside : Ui_today.intake -> string option
(** ["900 of 2 000 eaten"]; [None] without a target. *)

val protein_text : eaten:float -> target:float -> string
(** ["62 / 140 g"], whole grams. *)

type window_row = {
  label : string;  (** ["Window closes 20:00"] or ["Fasting until 12:00"] *)
  value : string;  (** What is left of the phase: ["5 h"] *)
  elapsed : float;  (** Share of this phase gone, 0 to 1. *)
  from_ : string;  (** The phase's start, ["12:00"]. *)
  until : string;  (** Its end. *)
  is_open : bool;
}

val window_row : now:float -> Ui_today.eating_window -> window_row
(** The eating window or the fast as it stands [now], rolled on past a phase the
    context has not caught up with. *)

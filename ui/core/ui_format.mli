(** Display text for nutrition and weight values. *)

val kcal : int -> string
(** ["1850 kcal"]. *)

val thousands : int -> string
(** ["1 100"]: digits grouped by threes with a narrow no-break space. *)

val one_decimal : float -> string
(** ["81.6"]: tenths, rounded half away from zero. *)

val grams : float -> string
(** To 0.1 g without a trailing zero: ["74.9 g"], ["80 g"]. *)

val kg : float -> string
(** To 0.1 kg, always one decimal: ["81.3 kg"]. *)

val signed_kg : float -> string
(** A change, signed: ["+0.4 kg"], ["−1.2 kg"], ["0.0 kg"]. *)

val sentence : string -> string
(** The text ending in a full stop, unless it already ends a sentence. *)

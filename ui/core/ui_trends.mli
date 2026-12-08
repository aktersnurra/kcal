(** The Trends page's model, from [get_daily_series]. *)

type day = {
  date : string;
  calorie_target_kcal : int option;  (** [None] without goals. *)
  meal_count : int;
  calories_kcal : int option;  (** [None]: nothing logged, so unknown. *)
  protein_g : float option;
  mean_weight_kg : float option;
}

type t = {
  from_date : string;
  to_date : string;
  timezone : string;
  days : day list;
}

val decode : t Ui_decode.t

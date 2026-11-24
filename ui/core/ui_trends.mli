(** The Trends page's model, from [get_daily_series] or [query_weights]. *)

type day = {
  date : string;
  calorie_target_kcal : int option;  (** [None] without goals. *)
  meal_count : int;
  calories_kcal : int option;  (** [None]: nothing logged, so unknown. *)
  protein_g : float option;
  mean_weight_kg : float option;
}

type weigh_in = {
  id : string;
  measured_at : float;
  weight_kg : float;
  source : string;
}

type t =
  | Days of {
      from_date : string;
      to_date : string;
      timezone : string;
      days : day list;
    }
  | Weights of weigh_in list

val decode : t Ui_decode.t
(** [Days] for a result with [days], [Weights] for one with [weights]. *)

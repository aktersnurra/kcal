(** The Today page's model, from [get_context]. *)

type intake = {
  date : string;
  meal_count : int;
  calories_kcal : int option;
  protein_g : float option;
  calorie_target_kcal : int option;
  remaining_kcal : int option;
  remaining_protein_g : float option;
}

type eating_window_status = Open_until of float | Closed_until of float

type eating_window = {
  status : eating_window_status;
  hours_since_last_meal : float option;
}

type weight = { weight_kg : float; measured_at : float }

type weight_trend =
  | Single_reading of weight
  | Trend of {
      weigh_in_count : int;
      first_kg : float;
      last_kg : float;
      change_kg : float;
      span_days : float;
      slope_kg_per_week : float;
    }

type target_weight = {
  target_kg : float;
  remaining_kg : float;
  weeks_to_target : float option;
}

type implied_maintenance = Estimate of float | Unavailable of string

type week = {
  day_count : int;
  logged_day_count : int;
  avg_calories_kcal : float option;
  avg_protein_g : float option;
  days_at_or_under_calorie_target : int option;
  days_at_or_over_protein_target : int option;
  days_within_eating_window : int option;
}

type t = {
  now : float;
  timezone : string;
  protein_target_g : float option;
  today : intake;
  eating_window : eating_window option;
  latest_weight : weight option;
  last_7_days : week;
  weight_trend : weight_trend option;
  target_weight : target_weight option;
  implied_maintenance : implied_maintenance;
}

val decode : t Ui_decode.t

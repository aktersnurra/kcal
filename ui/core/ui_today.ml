open Ui_decode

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

let intake json =
  let* date = field "date" string json in
  let* meal_count = field "meal_count" int json in
  let* calories_kcal = field "calories_kcal" (nullable int) json in
  let* protein_g = field "protein_g" (nullable number) json in
  let* calorie_target_kcal = field "calorie_target_kcal" (nullable int) json in
  let* remaining_kcal = field "remaining_kcal" (nullable int) json in
  let* remaining_protein_g =
    field "remaining_protein_g" (nullable number) json
  in
  Ok
    {
      date;
      meal_count;
      calories_kcal;
      protein_g;
      calorie_target_kcal;
      remaining_kcal;
      remaining_protein_g;
    }

let eating_window json =
  let* is_open = field "open" bool json in
  let* status =
    if is_open then
      Result.map (fun at -> Open_until at) (field "closes_at" timestamp json)
    else
      Result.map (fun at -> Closed_until at) (field "opens_at" timestamp json)
  in
  let* hours_since_last_meal =
    field "hours_since_last_meal" (nullable number) json
  in
  Ok { status; hours_since_last_meal }

let weight json =
  let* weight_kg = field "weight_kg" number json in
  let* measured_at = field "measured_at" timestamp json in
  Ok { weight_kg; measured_at }

let weight_trend json =
  let* kind = field "kind" string json in
  match kind with
  | "single_reading" -> Result.map (fun w -> Single_reading w) (weight json)
  | "trend" ->
      let* weigh_in_count = field "weigh_in_count" int json in
      let* first_kg = field "first_kg" number json in
      let* last_kg = field "last_kg" number json in
      let* change_kg = field "change_kg" number json in
      let* span_days = field "span_days" number json in
      let* slope_kg_per_week = field "slope_kg_per_week" number json in
      Ok
        (Trend
           {
             weigh_in_count;
             first_kg;
             last_kg;
             change_kg;
             span_days;
             slope_kg_per_week;
           })
  | _ -> field "kind" (fun _ -> fail "single_reading or trend") json

let target_weight json =
  let* target_kg = field "target_kg" number json in
  let* remaining_kg = field "remaining_kg" number json in
  let* weeks_to_target = field "weeks_to_target" (nullable number) json in
  Ok { target_kg; remaining_kg; weeks_to_target }

let implied_maintenance json =
  let* kcal = field "kcal" (nullable number) json in
  match kcal with
  | Some kcal -> Ok (Estimate kcal)
  | None ->
      Result.map
        (fun reason -> Unavailable reason)
        (field "unavailable_reason" string json)

let week json =
  let* day_count = field "day_count" int json in
  let* logged_day_count = field "logged_day_count" int json in
  let* avg_calories_kcal = field "avg_calories_kcal" (nullable number) json in
  let* avg_protein_g = field "avg_protein_g" (nullable number) json in
  let* days_at_or_under_calorie_target =
    field "calorie_target" (nullable (field "days_at_or_under" int)) json
  in
  let* days_at_or_over_protein_target =
    field "protein_target" (nullable (field "days_at_or_over" int)) json
  in
  let* days_within_eating_window =
    field "eating_window" (nullable (field "days_within" int)) json
  in
  Ok
    {
      day_count;
      logged_day_count;
      avg_calories_kcal;
      avg_protein_g;
      days_at_or_under_calorie_target;
      days_at_or_over_protein_target;
      days_within_eating_window;
    }

let decode json =
  let* now = field "now" timestamp json in
  let* timezone = field "timezone" string json in
  let* protein_target_g =
    field "goals" (nullable (field "protein_target_g" (nullable number))) json
  in
  let* today = field "today" intake json in
  let* eating_window = field "eating_window" (nullable eating_window) json in
  let* latest_weight = field "latest_weight" (nullable weight) json in
  let* last_7_days = field "last_7_days" week json in
  let* weight_trend =
    field "last_28_days" (field "weight_trend" (nullable weight_trend)) json
  in
  let* target_weight =
    field "last_28_days" (field "target_weight" (nullable target_weight)) json
  in
  let* implied_maintenance =
    field "last_28_days" (field "implied_maintenance" implied_maintenance) json
  in
  Ok
    {
      now;
      timezone;
      protein_target_g = Option.join protein_target_g;
      today;
      eating_window;
      latest_weight;
      last_7_days;
      weight_trend;
      target_weight;
      implied_maintenance;
    }

open Ui_decode

type day = {
  date : string;
  calorie_target_kcal : int option;
  meal_count : int;
  calories_kcal : int option;
  protein_g : float option;
  mean_weight_kg : float option;
}

type t = {
  from_date : string;
  to_date : string;
  timezone : string;
  days : day list;
}

let day json =
  let* date = field "date" string json in
  let* calorie_target_kcal = field "calorie_target_kcal" (nullable int) json in
  let* meal_count = field "meal_count" int json in
  let* calories_kcal = field "calories_kcal" (nullable int) json in
  let* protein_g = field "protein_g" (nullable number) json in
  let* mean_weight_kg = field "mean_weight_kg" (nullable number) json in
  Ok
    {
      date;
      calorie_target_kcal;
      meal_count;
      calories_kcal;
      protein_g;
      mean_weight_kg;
    }

let decode json =
  let* days = field "days" (list day) json in
  let* from_date = field "from_date" string json in
  let* to_date = field "to_date" string json in
  let* timezone = field "timezone" string json in
  Ok { from_date; to_date; timezone; days }

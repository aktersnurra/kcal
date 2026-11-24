open Ui_decode

type day = {
  date : string;
  calorie_target_kcal : int option;
  meal_count : int;
  calories_kcal : int option;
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

let weigh_in json =
  let* id = field "id" string json in
  let* measured_at = field "measured_at" timestamp json in
  let* weight_kg = field "weight_kg" number json in
  let* source = field "source" string json in
  Ok { id; measured_at; weight_kg; source }

let decode json =
  let* days = field_opt "days" (list day) json in
  match days with
  | Some days ->
      let* from_date = field "from_date" string json in
      let* to_date = field "to_date" string json in
      let* timezone = field "timezone" string json in
      Ok (Days { from_date; to_date; timezone; days })
  | None -> (
      let* weights = field_opt "weights" (list weigh_in) json in
      match weights with
      | Some weights -> Ok (Weights weights)
      | None -> fail "a days or weights result")

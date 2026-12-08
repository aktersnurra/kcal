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
  opens : string;
  closes : string;
}

type t = {
  now : float;
  timezone : string;
  protein_target_g : float option;
  today : intake;
  eating_window : eating_window option;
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

(* The bounds come from the goals beside the window. *)
let eating_window ~opens ~closes json =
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
  Ok { status; hours_since_last_meal; opens; closes }

let decode json =
  let* now = field "now" timestamp json in
  let* timezone = field "timezone" string json in
  let* protein_target_g =
    field "goals" (nullable (field "protein_target_g" (nullable number))) json
  in
  let* today = field "today" intake json in
  let* eating_window =
    let* window = field "eating_window" (nullable (fun json -> Ok json)) json in
    match window with
    | None -> Ok None
    | Some _ ->
        let* opens = field "goals" (field "eating_window_start" string) json in
        let* closes = field "goals" (field "eating_window_end" string) json in
        field "eating_window" (nullable (eating_window ~opens ~closes)) json
  in
  Ok
    {
      now;
      timezone;
      protein_target_g = Option.join protein_target_g;
      today;
      eating_window;
    }

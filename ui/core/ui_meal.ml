open Ui_decode

type estimate = {
  description : string;
  calories_kcal : int;
  protein_g : float;
  carbs_g : float option;
  fat_g : float option;
  confidence : float option;
  estimate_source : string option;
  notes : string option;
}

type revision = {
  revision : int;
  revised_at : float;
  reason : string option;
  previous : estimate;
}

type item = { id : string; estimate : estimate; revisions : revision list }

type meal = {
  id : string;
  eaten_at : float;
  label : string option;
  calories_kcal : int;
  protein_g : float;
  carbs_g : float option;
  fat_g : float option;
  items : item list;
}

type t = Meal of meal | Deleted

let estimate json =
  let* description = field "description" string json in
  let* calories_kcal = field "calories_kcal" int json in
  let* protein_g = field "protein_g" number json in
  let* carbs_g = field "carbs_g" (nullable number) json in
  let* fat_g = field "fat_g" (nullable number) json in
  let* confidence = field "confidence" (nullable number) json in
  let* estimate_source = field "estimate_source" (nullable string) json in
  let* notes = field "notes" (nullable string) json in
  Ok
    {
      description;
      calories_kcal;
      protein_g;
      carbs_g;
      fat_g;
      confidence;
      estimate_source;
      notes;
    }

let revision json =
  let* revision = field "revision" int json in
  let* revised_at = field "revised_at" timestamp json in
  let* reason = field "reason" (nullable string) json in
  let* previous = field "previous" estimate json in
  Ok { revision; revised_at; reason; previous }

let item json : (item, error) result =
  let* id = field "id" string json in
  let* estimate = estimate json in
  let* revisions = field_opt "revisions" (list revision) json in
  Ok { id; estimate; revisions = Option.value revisions ~default:[] }

let meal json =
  let* id = field "id" string json in
  let* eaten_at = field "eaten_at" timestamp json in
  let* label = field "label" (nullable string) json in
  let* calories_kcal = field "calories_kcal" int json in
  let* protein_g = field "protein_g" number json in
  let* carbs_g = field "carbs_g" (nullable number) json in
  let* fat_g = field "fat_g" (nullable number) json in
  let* items = field "items" (list item) json in
  Ok { id; eaten_at; label; calories_kcal; protein_g; carbs_g; fat_g; items }

let decode json =
  let* deleted = field_opt "deleted" bool json in
  match deleted with
  | Some true -> Ok Deleted
  | Some false -> field "deleted" (fun _ -> fail "true") json
  | None -> Result.map (fun meal -> Meal meal) (meal json)

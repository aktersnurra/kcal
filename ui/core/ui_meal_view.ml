let separator = " \u{00b7} "

let title (meal : Ui_meal.meal) =
  match meal.label with
  | Some label when String.length label > 0 -> String.capitalize_ascii label
  | _ -> "Meal"

let macro_line ~protein_g ~carbs_g ~fat_g =
  let part name =
    Option.map (fun grams -> Ui_format.grams grams ^ " " ^ name)
  in
  List.filter_map Fun.id
    [ part "protein" (Some protein_g); part "carbs" carbs_g; part "fat" fat_g ]
  |> String.concat separator

let rough_below = 0.5

let item_detail (estimate : Ui_meal.estimate) =
  let rough =
    match estimate.confidence with
    | Some confidence when confidence < rough_below -> Some "rough estimate"
    | _ -> None
  in
  List.filter_map Fun.id
    [
      Some
        (macro_line ~protein_g:estimate.protein_g ~carbs_g:estimate.carbs_g
           ~fat_g:estimate.fat_g);
      rough;
      estimate.estimate_source;
    ]
  |> String.concat separator

let revision_text (revision : Ui_meal.revision) =
  let was = "was " ^ Ui_format.kcal revision.previous.calories_kcal in
  match revision.reason with
  | Some reason -> was ^ separator ^ reason
  | None -> was

let removed_item_context ~(before : Ui_meal.meal) ~(item : Ui_meal.item)
    ~(after : Ui_meal.meal) =
  let name =
    match before.label with
    | Some label -> Printf.sprintf "meal %s (%s)" before.id label
    | None -> "meal " ^ before.id
  in
  Printf.sprintf
    "The user removed item %s '%s' (%s) from %s; the meal is now %s." item.id
    item.estimate.description
    (Ui_format.kcal item.estimate.calories_kcal)
    name
    (Ui_format.kcal after.calories_kcal)

let deleted_meal_context (meal : Ui_meal.meal) =
  let details =
    match meal.label with
    | Some label -> label ^ ", " ^ Ui_format.kcal meal.calories_kcal
    | None -> Ui_format.kcal meal.calories_kcal
  in
  Printf.sprintf "The user deleted meal %s (%s)." meal.id details

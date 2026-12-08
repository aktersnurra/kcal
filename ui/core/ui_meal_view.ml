let title (meal : Ui_meal.meal) =
  match meal.label with
  | Some label when String.length label > 0 -> String.capitalize_ascii label
  | _ -> "Meal"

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

let shown_context (meal : Ui_meal.meal) =
  Printf.sprintf "The card now shows meal %s (%s, %s): %s." meal.id (title meal)
    (Ui_format.kcal meal.calories_kcal)
    (String.concat ", "
       (List.map
          (fun (item : Ui_meal.item) ->
            Printf.sprintf "%s (%s)" item.estimate.description
              (Ui_format.kcal item.estimate.calories_kcal))
          meal.items))

let deleted_meal_shown (meal : Ui_meal.meal) =
  Printf.sprintf "The card shows that meal %s was deleted." meal.id

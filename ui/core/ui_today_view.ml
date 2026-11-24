let separator = " \u{00b7} "
let minus = "\u{2212}"

let headline (intake : Ui_today.intake) =
  match (intake.remaining_kcal, intake.calories_kcal) with
  | Some remaining, _ when remaining > 0 ->
      Printf.sprintf "%d kcal left" remaining
  | Some remaining, _ when remaining < 0 ->
      Printf.sprintf "%d kcal over" (-remaining)
  | Some _, _ -> "Target reached"
  | None, Some eaten -> Ui_format.kcal eaten ^ " eaten"
  | None, None -> "Nothing logged yet"

let plural count one many = if count = 1 then one else Printf.sprintf many count

let intake_line (intake : Ui_today.intake) =
  match (intake.calories_kcal, intake.calorie_target_kcal) with
  | Some eaten, Some target -> Printf.sprintf "%d of %d kcal eaten" eaten target
  | None, _ -> "Nothing logged today"
  | Some _, None -> plural intake.meal_count "1 meal logged" "%d meals logged"

let window_is_open ~now (window : Ui_today.eating_window) =
  match window.status with
  | Open_until until -> until > now
  | Closed_until until -> until <= now

let window_line ~now (window : Ui_today.eating_window) =
  match window.status with
  | Open_until until when until <= now -> "Window closed"
  | Closed_until until when until <= now -> "Window open"
  | Open_until until ->
      "Window open" ^ separator ^ "closes in " ^ Ui_time.countdown ~now ~until
  | Closed_until until ->
      "Fasting" ^ separator ^ "opens in " ^ Ui_time.countdown ~now ~until

(* A rate to the hundredth, signed like Ui_format.signed_kg. *)
let signed_rate value =
  let hundredths = Float.to_int (Float.round (value *. 100.)) in
  let sign =
    if hundredths > 0 then "+" else if hundredths < 0 then minus else ""
  in
  let hundredths = abs hundredths in
  Printf.sprintf "%s%d.%02d" sign (hundredths / 100) (hundredths mod 100)

let trend_line = function
  | Ui_today.Single_reading _ -> "One weigh-in in the last 28 days"
  | Trend { change_kg; span_days; slope_kg_per_week; _ } ->
      let days = Float.to_int (Float.round span_days) in
      Printf.sprintf "%s in %s%s%s kg/week"
        (Ui_format.signed_kg change_kg)
        (plural days "1 day" "%d days")
        separator
        (signed_rate slope_kg_per_week)

let target_line (target : Ui_today.target_weight) =
  let remaining = target.remaining_kg in
  if Float.abs remaining < 0.05 then "At target weight"
  else
    let amount =
      Printf.sprintf "%s to %s"
        (Ui_format.kg (Float.abs remaining))
        (if remaining > 0. then "lose" else "gain")
    in
    match target.weeks_to_target with
    | Some weeks when weeks > 0. ->
        let weeks = max 1 (Float.to_int (Float.round weeks)) in
        amount ^ separator ^ "about "
        ^ plural weeks "1 week" "%d weeks"
        ^ " at this pace"
    | _ -> amount

let week_line (week : Ui_today.week) =
  if week.logged_day_count = 0 then
    Printf.sprintf "Nothing logged in the last %d days" week.day_count
  else
    let parts =
      [
        Some
          (Printf.sprintf "%d of %d days logged" week.logged_day_count
             week.day_count);
        Option.map
          (fun kcal ->
            Printf.sprintf "avg %d kcal" (Float.to_int (Float.round kcal)))
          week.avg_calories_kcal;
        Option.map
          (fun days -> plural days "1 day" "%d days" ^ " at or under target")
          week.days_at_or_under_calorie_target;
        Option.map
          (fun days -> "protein met " ^ plural days "1 day" "%d days")
          week.days_at_or_over_protein_target;
      ]
    in
    String.concat separator (List.filter_map Fun.id parts)

let maintenance_line = function
  | Ui_today.Estimate kcal ->
      Printf.sprintf "Maintenance \u{2248} %d kcal"
        (Float.to_int (Float.round kcal))
  | Unavailable "no_intake_logged" -> "Maintenance needs logged meals"
  | Unavailable "no_weight_trend" -> "Maintenance needs a weight trend"
  | Unavailable "weigh_in_span_too_short" ->
      "Maintenance needs a longer weigh-in history"
  | Unavailable _ -> "Maintenance is not available yet"

let parse_weight text =
  let text = String.map (function ',' -> '.' | c -> c) (String.trim text) in
  let digits_only =
    String.length text > 0
    && String.for_all (function '0' .. '9' | '.' -> true | _ -> false) text
  in
  match if digits_only then float_of_string_opt text else None with
  | Some kg when kg > 0. -> Ok kg
  | _ -> Error "Enter a weight in kg, such as 81.2."

let logged_weight_context ~id ~weight_kg =
  Printf.sprintf "The user logged a weight of %s (weigh-in %s)."
    (Ui_format.kg weight_kg) id

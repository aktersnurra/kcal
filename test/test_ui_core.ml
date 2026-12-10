open Hegel

let parse = Yojson.Safe.from_string

let decoded decode text =
  match decode (parse text) with
  | Ok value -> value
  | Error error -> Alcotest.fail (Ui_decode.error_to_string error)

(* The fixture with its one occurrence of [pattern] replaced. *)
let replace_once text ~pattern ~by =
  let length = String.length pattern in
  let rec find from =
    if from + length > String.length text then
      Alcotest.fail ("fixture has no " ^ pattern)
    else if String.equal (String.sub text from length) pattern then from
    else find (from + 1)
  in
  let at = find 0 in
  String.sub text 0 at ^ by
  ^ String.sub text (at + length) (String.length text - at - length)

let decode_error decode text =
  match decode (parse text) with
  | Ok _ -> Alcotest.fail "expected a decoding error"
  | Error error -> Ui_decode.error_to_string error

(* Decoders *)

let test_number_accepts_integers () =
  Alcotest.(check (float 0.)) "integer" 80. (decoded Ui_decode.number "80");
  Alcotest.(check (float 0.)) "float" 74.9 (decoded Ui_decode.number "74.9")

let test_errors_name_the_path () =
  let decode =
    Ui_decode.field "today"
      (Ui_decode.field "items"
         (Ui_decode.list (Ui_decode.field "kcal" Ui_decode.int)))
  in
  Alcotest.(check string)
    "nested path" "today.items[1].kcal: expected an integer"
    (decode_error decode {|{"today": {"items": [{"kcal": 1}, {"kcal": "x"}]}}|});
  Alcotest.(check string)
    "missing field" "today.items: expected a field"
    (decode_error decode {|{"today": {}}|})

let test_timestamps () =
  let check name expected text =
    Alcotest.(check (option (float 0.))) name expected (Ui_time.of_rfc3339 text)
  in
  check "epoch" (Some 0.) "1970-01-01T00:00:00Z";
  check "utc" (Some 1_765_015_200.) "2025-12-06T10:00:00Z";
  check "offset" (Some 1_765_015_200.) "2025-12-06T12:00:00+02:00";
  check "zero offset" (Some 1_765_015_200.) "2025-12-06T10:00:00+00:00";
  check "fraction" (Some 1_765_015_200.5) "2025-12-06T10:00:00.5Z";
  check "leap day" (Some 1_709_164_800.) "2024-02-29T00:00:00Z";
  check "no zone" None "2025-12-06T10:00:00";
  check "garbage" None "yesterday";
  check "month 13" None "2025-13-06T10:00:00Z"

let test_countdown () =
  let check name expected seconds =
    Alcotest.(check string)
      name expected
      (Ui_time.countdown ~now:1000. ~until:(1000. +. seconds))
  in
  check "hours and minutes" "2 h 15 min" ((2. *. 3600.) +. (15. *. 60.) +. 30.);
  check "whole hours" "3 h" (3. *. 3600.);
  check "minutes" "15 min" (15. *. 60.);
  check "under a minute" "under a minute" 30.;
  check "passed" "now" 0.;
  check "long passed" "now" (-600.)

let test_formatting () =
  Alcotest.(check string) "kcal" "1850 kcal" (Ui_format.kcal 1850);
  Alcotest.(check (list string))
    "thousands"
    [ "0"; "900"; "1\u{202f}100"; "12\u{202f}345"; "-1\u{202f}100" ]
    (List.map Ui_format.thousands [ 0; 900; 1100; 12345; -1100 ]);
  Alcotest.(check string) "grams" "74.9 g" (Ui_format.grams 74.9);
  Alcotest.(check string) "whole grams" "80 g" (Ui_format.grams 80.);
  Alcotest.(check string) "rounded grams" "74.9 g" (Ui_format.grams 74.94);
  Alcotest.(check string) "kg" "81.3 kg" (Ui_format.kg 81.25);
  Alcotest.(check string) "whole kg" "81.0 kg" (Ui_format.kg 81.);
  Alcotest.(check string) "gain" "+0.4 kg" (Ui_format.signed_kg 0.4);
  Alcotest.(check string) "loss" "\u{2212}1.2 kg" (Ui_format.signed_kg (-1.2));
  Alcotest.(check string) "no change" "0.0 kg" (Ui_format.signed_kg (-0.01));
  Alcotest.(check string)
    "sentence" "Not found."
    (Ui_format.sentence "Not found");
  Alcotest.(check string) "already" "Gone!" (Ui_format.sentence "Gone!");
  Alcotest.(check string) "empty" "" (Ui_format.sentence "")

(* Today *)

let empty_context =
  {|{
  "now": "2025-12-06T10:00:00Z", "timezone": "Europe/Stockholm", "goals": null,
  "today": {"date": "2025-12-06", "meal_count": 0, "calories_kcal": null,
            "protein_g": null, "calorie_target_kcal": null,
            "remaining_kcal": null, "remaining_protein_g": null},
  "eating_window": null, "latest_weight": null,
  "last_7_days": {"from_date": "2025-11-29", "to_date": "2025-12-05",
    "day_count": 7, "logged_day_count": 0, "avg_calories_kcal": null,
    "avg_protein_g": null, "calorie_target": null, "protein_target": null,
    "eating_window": null, "weight_trend": null, "target_weight": null,
    "implied_maintenance": {"kcal": null, "unavailable_reason": "no_intake_logged"}},
  "last_28_days": {"from_date": "2025-11-08", "to_date": "2025-12-05",
    "weight_trend": null, "target_weight": null,
    "implied_maintenance": {"kcal": null, "unavailable_reason": "no_weight_trend"}},
  "recent_products": []
}|}

let full_context =
  {|{
  "now": "2025-12-06T10:00:00Z", "timezone": "+01:00",
  "goals": {"timezone": "+01:00", "weekday_calorie_target_kcal": 2000,
            "weekend_calorie_target_kcal": 2200, "protein_target_g": 140,
            "eating_window_start": "12:00", "eating_window_end": "20:00",
            "fasting_hours": 16, "target_weight_kg": 78, "notes": null},
  "today": {"date": "2025-12-06", "meal_count": 2, "calories_kcal": 900,
            "protein_g": 61.5, "calorie_target_kcal": 2200,
            "remaining_kcal": 1300, "remaining_protein_g": 78.5},
  "eating_window": {"open": true, "closes_at": "2025-12-06T19:00:00Z",
                    "last_meal_at": "2025-12-06T09:00:00Z",
                    "hours_since_last_meal": 1},
  "latest_weight": {"id": "w1", "measured_at": "2025-12-06T06:00:00Z",
                    "weight_kg": 81.2, "source": "manual",
                    "created_at": "2025-12-06T06:00:00Z",
                    "updated_at": "2025-12-06T06:00:00Z"},
  "last_7_days": {"from_date": "2025-11-29", "to_date": "2025-12-05",
    "day_count": 7, "logged_day_count": 6, "avg_calories_kcal": 2050,
    "avg_protein_g": 131.2,
    "calorie_target": {"days_at_or_under": 4, "avg_vs_target_kcal": -20},
    "protein_target": {"days_at_or_over": 3},
    "eating_window": {"days_within": 5},
    "weight_trend": null, "target_weight": null,
    "implied_maintenance": {"kcal": 2400.5}},
  "last_28_days": {"from_date": "2025-11-08", "to_date": "2025-12-05",
    "weight_trend": {"kind": "trend", "weigh_in_count": 12, "first_kg": 83,
                     "last_kg": 81.2, "change_kg": -1.8, "span_days": 27,
                     "slope_kg_per_week": -0.45},
    "target_weight": {"target_kg": 78, "remaining_kg": 3.2,
                      "weeks_to_target": 7.1},
    "implied_maintenance": {"kcal": 2480}},
  "recent_products": []
}|}

let test_today_without_records () =
  let today = decoded Ui_today.decode empty_context in
  Alcotest.(check bool) "no protein target" true (today.protein_target_g = None);
  Alcotest.(check bool) "no window" true (today.eating_window = None);
  Alcotest.(check bool) "no intake" true (today.today.calories_kcal = None)

let test_today_with_records () =
  let today = decoded Ui_today.decode full_context in
  Alcotest.(check (option (float 0.)))
    "protein target" (Some 140.) today.protein_target_g;
  Alcotest.(check (option int)) "eaten" (Some 900) today.today.calories_kcal;
  match today.eating_window with
  | Some
      {
        status = Open_until closes_at;
        hours_since_last_meal = Some 1.;
        opens = "12:00";
        closes = "20:00";
      } ->
      Alcotest.(check (float 0.)) "closes" 1_765_047_600. closes_at
  | _ -> Alcotest.fail "expected an open window"

let test_today_closed_window () =
  let text =
    replace_once full_context ~pattern:{|"open": true, "closes_at"|}
      ~by:{|"open": false, "opens_at"|}
  in
  match (decoded Ui_today.decode text).eating_window with
  | Some { status = Closed_until _; _ } -> ()
  | _ -> Alcotest.fail "expected a closed window"

let test_today_names_a_bad_field () =
  let text =
    replace_once full_context ~pattern:{|"remaining_kcal": 1300|}
      ~by:{|"remaining_kcal": "lots"|}
  in
  Alcotest.(check string)
    "path" "today.remaining_kcal: expected an integer or null"
    (decode_error Ui_today.decode text)

(* Trends *)

let test_trends_days () =
  match
    decoded Ui_trends.decode
      {|{"from_date": "2025-12-01", "to_date": "2025-12-02", "timezone": "+01:00",
         "days": [
           {"date": "2025-12-01", "calorie_target_kcal": null,
            "meal_count": 0, "calories_kcal": null,
            "protein_g": null, "carbs_g": null, "fat_g": null,
            "weigh_in_count": 0, "mean_weight_kg": null},
           {"date": "2025-12-02", "calorie_target_kcal": 2000,
            "meal_count": 3, "calories_kcal": 1900,
            "protein_g": 120, "carbs_g": null, "fat_g": 60.5,
            "weigh_in_count": 1, "mean_weight_kg": 81}]}|}
  with
  | { days = [ unlogged; logged ]; timezone = "+01:00"; _ } ->
      Alcotest.(check (option int)) "unknown" None unlogged.calories_kcal;
      Alcotest.(check (option int)) "logged" (Some 1900) logged.calories_kcal;
      Alcotest.(check (option int)) "no goals" None unlogged.calorie_target_kcal;
      Alcotest.(check (option int))
        "target" (Some 2000) logged.calorie_target_kcal;
      Alcotest.(check (option (float 0.)))
        "weight" (Some 81.) logged.mean_weight_kg
  | _ -> Alcotest.fail "expected two days"

(* Meal *)

let estimate_fields description kcal =
  Printf.sprintf
    {|"description": %S, "calories_kcal": %d, "protein_g": 10, "carbs_g": null,
      "fat_g": 3.5, "confidence": 0.8, "estimate_source": "label",
      "notes": null, "product": null|}
    description kcal

let meal_json ~items =
  Printf.sprintf
    {|{"id": "m1", "eaten_at": "2025-12-06T08:12:00Z", "label": "breakfast",
       "calories_kcal": 450, "protein_g": 20, "carbs_g": null, "fat_g": 7,
       "items": [%s], "created_at": "2025-12-06T08:12:00Z",
       "updated_at": "2025-12-06T08:12:00Z"}|}
    (String.concat ", " items)

let item ?revisions id description kcal =
  Printf.sprintf
    {|{"id": %S, %s, "created_at": "2025-12-06T08:12:00Z",
       "updated_at": "2025-12-06T08:12:00Z"%s}|}
    id
    (estimate_fields description kcal)
    (match revisions with
    | None -> ""
    | Some revisions -> ", \"revisions\": [" ^ revisions ^ "]")

let test_meal () =
  match
    decoded Ui_meal.decode
      (meal_json ~items:[ item "i1" "oats" 300; item "i2" "oat milk" 150 ])
  with
  | Meal { label = Some "breakfast"; items = [ oats; milk ]; _ } ->
      Alcotest.(check string) "first" "oats" oats.estimate.description;
      Alcotest.(check int) "second" 150 milk.estimate.calories_kcal;
      Alcotest.(check int) "no revisions" 0 (List.length oats.revisions)
  | _ -> Alcotest.fail "expected a meal with two items"

let test_meal_revisions () =
  let revision =
    Printf.sprintf
      {|{"revision": 1, "revised_at": "2025-12-06T09:00:00Z",
         "reason": "bigger bowl", "previous": {%s}}|}
      (estimate_fields "oats" 200)
  in
  match
    decoded Ui_meal.decode
      (meal_json ~items:[ item ~revisions:revision "i1" "oats" 300 ])
  with
  | Meal { items = [ { revisions = [ revision ]; _ } ]; _ } ->
      Alcotest.(check (option string))
        "reason" (Some "bigger bowl") revision.reason;
      Alcotest.(check int) "previous" 200 revision.previous.calories_kcal
  | _ -> Alcotest.fail "expected one revision"

let test_meal_deleted () =
  Alcotest.(check bool)
    "deleted" true
    (decoded Ui_meal.decode {|{"deleted": true}|} = Ui_meal.Deleted)

(* Chart geometry *)

let test_domain () =
  Alcotest.(check (option (pair (float 1e-9) (float 1e-9))))
    "padded"
    (Some (75.05, 84.95))
    (Ui_chart.domain [ 75.5; 84.5 ]);
  Alcotest.(check (option (pair (float 1e-9) (float 1e-9))))
    "min span"
    (Some (79.5, 80.5))
    (Ui_chart.domain [ 80.; 80. ]);
  Alcotest.(check bool) "empty" true (Ui_chart.domain [] = None)

let test_segments_split_at_gaps () =
  let x = Ui_chart.scale ~domain:(0., 4.) ~range:(0., 400.)
  and y = Ui_chart.scale ~domain:(0., 10.) ~range:(100., 0.) in
  Alcotest.(check (list (list (pair (float 1e-9) (float 1e-9)))))
    "two runs"
    [ [ (0., 100.); (100., 50.) ]; [ (300., 0.) ] ]
    (Ui_chart.segments ~x ~y
       [ (0., Some 0.); (1., Some 5.); (2., None); (3., Some 10.) ])

let finite_floats = floats ~min_value:(-1e6) ~max_value:1e6 ()

let%hegel_test any_domain_holds_its_values tc =
  let values = draw tc (lists finite_floats ~min_size:1 ()) in
  match Ui_chart.domain values with
  | None -> assert false
  | Some (low, high) ->
      assert (low < high);
      List.iter (fun value -> assert (low <= value && value <= high)) values

let%hegel_test any_point_lands_inside_the_plot tc =
  let values =
    draw tc (lists (floats ~min_value:(-1e6) ~max_value:1e6 ()) ~min_size:1 ())
  in
  let width = draw tc (floats ~min_value:1. ~max_value:2000. ())
  and height = draw tc (floats ~min_value:1. ~max_value:2000. ()) in
  match Ui_chart.domain values with
  | None -> assert false
  | Some domain ->
      let count = float_of_int (List.length values) in
      let x = Ui_chart.scale ~domain:(0., count) ~range:(0., width)
      and y = Ui_chart.scale ~domain ~range:(height, 0.) in
      let series = List.mapi (fun i v -> (float_of_int i, Some v)) values in
      List.iter
        (List.iter (fun (px, py) ->
             assert (0. <= px && px <= width);
             assert (0. <= py && py <= height)))
        (Ui_chart.segments ~x ~y series)

let%hegel_test any_scale_keeps_order tc =
  let a = draw tc finite_floats and b = draw tc finite_floats in
  let domain =
    match Ui_chart.domain [ a; b ] with Some d -> d | None -> assert false
  in
  let scale = Ui_chart.scale ~domain ~range:(0., 100.) in
  if a < b then assert (Ui_chart.apply scale a <= Ui_chart.apply scale b)

let%hegel_test missing_values_never_become_points tc =
  let series =
    draw tc
      (lists
         (floats ~min_value:0. ~max_value:100. ())
         ~min_size:0 ~max_size:50 ())
  in
  let gaps = draw tc (lists (booleans ()) ~min_size:0 ~max_size:50 ()) in
  let series =
    List.mapi
      (fun i value ->
        let gap =
          match List.nth_opt gaps i with Some g -> g | None -> false
        in
        (float_of_int i, if gap then None else Some value))
      series
  in
  let x = Ui_chart.scale ~domain:(0., 50.) ~range:(0., 500.)
  and y = Ui_chart.scale ~domain:(0., 100.) ~range:(100., 0.) in
  let points = List.concat (Ui_chart.segments ~x ~y series) in
  let present = List.filter (fun (_, v) -> Option.is_some v) series in
  assert (List.length points = List.length present)

(* Action controls *)

let action_state =
  Alcotest.testable (fun f _ -> Format.pp_print_string f "<state>") ( = )

let check_state name expected control =
  Alcotest.check action_state name expected (Ui_action.state control)

let test_safe_action_calls_once () =
  let control, effect_ = Ui_action.press Safe Ui_action.idle in
  check_state "pending" Pending control;
  Alcotest.(check bool) "calls" true (effect_ = Call);
  let control, effect_ = Ui_action.press Safe control in
  check_state "still pending" Pending control;
  Alcotest.(check bool) "no second call" true (effect_ = Nothing);
  check_state "succeeds" Idle (Ui_action.succeeded control)

let test_destructive_action_confirms () =
  let control, effect_ = Ui_action.press Destructive Ui_action.idle in
  let number =
    match (Ui_action.state control, effect_) with
    | Confirming number, Expire_confirmation_later later when number = later ->
        number
    | _ -> Alcotest.fail "expected a confirmation with a timeout"
  in
  let control, effect_ = Ui_action.press Destructive control in
  check_state "pending" Pending control;
  Alcotest.(check bool) "calls" true (effect_ = Call);
  check_state "late timeout ignored" Pending
    (Ui_action.confirmation_expired number control)

let test_confirmation_expires () =
  let first, effect_ = Ui_action.press Destructive Ui_action.idle in
  let first_number =
    match effect_ with
    | Expire_confirmation_later number -> number
    | _ -> Alcotest.fail "expected a timeout"
  in
  let expired = Ui_action.confirmation_expired first_number first in
  check_state "expired" Idle expired;
  (* A stale timeout from the first confirmation must not end the second. *)
  let second, _ = Ui_action.press Destructive expired in
  Alcotest.(check bool)
    "new number" true
    (Ui_action.state second <> Ui_action.state first);
  check_state "stale timeout ignored" (Ui_action.state second)
    (Ui_action.confirmation_expired first_number second)

let test_failure_allows_retry () =
  let pending, _ = Ui_action.press Safe Ui_action.idle in
  let control = Ui_action.failed "not found" pending in
  check_state "failed" (Failed "not found") control;
  let retried, effect_ = Ui_action.press Safe control in
  check_state "retry pending" Pending retried;
  Alcotest.(check bool) "retry calls" true (effect_ = Call);
  match Ui_action.press Destructive control with
  | confirming, Expire_confirmation_later _ -> (
      match Ui_action.state confirming with
      | Confirming _ -> ()
      | _ -> Alcotest.fail "a destructive retry confirms again")
  | _ -> Alcotest.fail "a destructive retry confirms again"

(* Meal card *)

let contains text ~fragment =
  let length = String.length fragment in
  let rec go from =
    from + length <= String.length text
    && (String.equal (String.sub text from length) fragment || go (from + 1))
  in
  go 0

let breakfast_json =
  meal_json ~items:[ item "i1" "oats" 300; item "i2" "oat milk" 150 ]

let breakfast () =
  match decoded Ui_meal.decode breakfast_json with
  | Meal meal -> meal
  | Deleted -> Alcotest.fail "expected a meal"

let test_meal_text () =
  let meal = breakfast () in
  Alcotest.(check string) "title" "Breakfast" (Ui_meal_view.title meal);
  Alcotest.(check string)
    "untitled" "Meal"
    (Ui_meal_view.title { meal with label = None });
  ()

let test_meal_context_text () =
  let before = breakfast () in
  let milk = List.nth before.items 1 in
  let after =
    { before with items = [ List.hd before.items ]; calories_kcal = 300 }
  in
  Alcotest.(check string)
    "removed"
    "The user removed item i2 'oat milk' (150 kcal) from meal m1 (breakfast); \
     the meal is now 300 kcal."
    (Ui_meal_view.removed_item_context ~before ~item:milk ~after);
  Alcotest.(check string)
    "deleted" "The user deleted meal m1 (breakfast, 450 kcal)."
    (Ui_meal_view.deleted_meal_context before)

let showing () =
  let model, effects =
    Ui_meal_page.update Ui_meal_page.init
      (Host
         (Tool_result
            {
              is_error = false;
              structured_content = Some (parse breakfast_json);
              text = "";
            }))
  in
  (match effects with
  | [ Offer_tools [ tool ] ] ->
      Alcotest.(check string) "the card's tool" "refresh" tool.name;
      Alcotest.(check bool)
        "names its meal" true
        (contains tool.description ~fragment:"meal m1")
  | _ -> Alcotest.fail "expected the card's tool offered");
  model

let test_meal_page_shows_results () =
  (match (showing ()).phase with
  | Showing meal -> Alcotest.(check int) "items" 2 (List.length meal.items)
  | _ -> Alcotest.fail "expected the meal");
  let failed, _ =
    Ui_meal_page.update Ui_meal_page.init
      (Host
         (Tool_result
            {
              is_error = true;
              structured_content = None;
              text = "Meal not found";
            }))
  in
  Alcotest.(check bool)
    "tool error" true
    (failed.phase = Unavailable "Meal not found");
  let unreadable, _ =
    Ui_meal_page.update Ui_meal_page.init
      (Host
         (Tool_result
            {
              is_error = false;
              structured_content = Some (parse {|{"id": 1}|});
              text = "";
            }))
  in
  match unreadable.phase with
  | Unavailable _ -> ()
  | _ -> Alcotest.fail "expected unreadable"

let test_meal_page_removes_an_item () =
  let model = showing () in
  let model, effects = Ui_meal_page.update model (Press_remove "i2") in
  let number =
    match effects with
    | [ After (ms, Removal_confirmation_expired ("i2", number)) ] ->
        Alcotest.(check int) "timeout" Ui_meal_page.confirmation_ms ms;
        number
    | _ -> Alcotest.fail "expected a confirmation timeout"
  in
  let model, effects = Ui_meal_page.update model (Press_remove "i2") in
  Alcotest.(check bool)
    "calls" true
    (effects
    = [
        Call_tool
          (Remove_item "i2", "delete_meal_item", `Assoc [ ("id", `String "i2") ]);
      ]);
  Alcotest.(check bool) "busy" true (Ui_meal_page.busy model);
  let ignored, effects = Ui_meal_page.update model (Press_remove "i1") in
  Alcotest.(check int) "one action at a time" 0 (List.length effects);
  Alcotest.(check bool) "unchanged" true (ignored = model);
  let model, _ =
    Ui_meal_page.update model (Removal_confirmation_expired ("i2", number))
  in
  let after = meal_json ~items:[ item "i1" "oats" 300 ] in
  let model, effects =
    Ui_meal_page.update model
      (Host (Call_finished (Remove_item "i2", parse after)))
  in
  (match effects with
  | [ Tell_model text ] ->
      Alcotest.(check bool)
        "names the item" true
        (contains text ~fragment:"'oat milk'")
  | _ -> Alcotest.fail "expected the model to be told");
  Alcotest.(check bool) "idle" false (Ui_meal_page.busy model);
  match model.phase with
  | Showing meal ->
      Alcotest.(check int) "one item" 1 (List.length meal.items);
      Alcotest.(check bool)
        "last item stays" false
        (Ui_meal_page.can_remove_items meal);
      let _, effects = Ui_meal_page.update model (Press_remove "i1") in
      Alcotest.(check int) "cannot remove the last item" 0 (List.length effects)
  | _ -> Alcotest.fail "expected the updated meal"

let test_meal_page_failed_removal () =
  let model = showing () in
  let model, _ = Ui_meal_page.update model (Press_remove "i1") in
  let model, _ = Ui_meal_page.update model (Press_remove "i1") in
  let model, effects =
    Ui_meal_page.update model
      (Host (Call_failed (Remove_item "i1", "not found")))
  in
  Alcotest.(check int) "nothing to do" 0 (List.length effects);
  Alcotest.(check bool)
    "failed" true
    (Ui_action.state (Ui_meal_page.removal model "i1") = Failed "not found");
  match model.phase with
  | Showing meal -> Alcotest.(check int) "unchanged" 2 (List.length meal.items)
  | _ -> Alcotest.fail "expected the meal"

let test_meal_page_deletes_the_meal () =
  let model = showing () in
  let model, _ = Ui_meal_page.update model Press_delete in
  let model, effects = Ui_meal_page.update model Press_delete in
  Alcotest.(check bool)
    "calls" true
    (effects
    = [
        Call_tool (Delete_meal, "delete_meal", `Assoc [ ("id", `String "m1") ]);
      ]);
  let model, effects =
    Ui_meal_page.update model
      (Host (Call_finished (Delete_meal, parse {|{"deleted": true}|})))
  in
  (match effects with
  | [ Tell_model text ] ->
      Alcotest.(check bool)
        "names the meal" true
        (contains text ~fragment:"meal m1")
  | _ -> Alcotest.fail "expected the model to be told");
  match model.phase with
  | Deleted meal -> Alcotest.(check string) "meal" "m1" meal.id
  | _ -> Alcotest.fail "expected deleted"

let test_meal_page_show_all () =
  let model = showing () in
  Alcotest.(check bool) "first items" false model.show_all;
  let model, _ = Ui_meal_page.update model Toggle_show_all in
  Alcotest.(check bool) "all" true model.show_all

let test_meal_page_edit_toggle () =
  let model = showing () in
  let model, _ = Ui_meal_page.update model Toggle_editing in
  Alcotest.(check bool) "editing" true model.editing;
  let model, _ = Ui_meal_page.update model Toggle_editing in
  Alcotest.(check bool) "done" false model.editing

(* Today page *)

let full_today () = decoded Ui_today.decode full_context

let intake ?calories_kcal ?calorie_target_kcal ?remaining_kcal ?(meal_count = 0)
    () : Ui_today.intake =
  {
    date = "2025-12-06";
    meal_count;
    calories_kcal;
    protein_g = None;
    calorie_target_kcal;
    remaining_kcal;
    remaining_protein_g = None;
  }

let test_today_hero () =
  let check name expected intake =
    let hero = Ui_today_view.hero intake in
    Alcotest.(check (triple string string (option string)))
      name expected
      (hero.figure, hero.unit_, hero.flag)
  in
  check "left" ("1\u{202f}300", "kcal left", None) (full_today ()).today;
  check "over"
    ("300", "kcal", Some "over")
    (intake ~calories_kcal:2500 ~calorie_target_kcal:2200 ~remaining_kcal:(-300)
       ());
  check "reached" ("0", "kcal left", None)
    (intake ~calories_kcal:2200 ~calorie_target_kcal:2200 ~remaining_kcal:0 ());
  check "no target"
    ("900", "kcal eaten", None)
    (intake ~calories_kcal:900 ~meal_count:2 ());
  check "nothing" ("0", "kcal eaten", None) (intake ());
  let aside name expected intake =
    Alcotest.(check (option string))
      name expected
      (Ui_today_view.intake_aside intake)
  in
  aside "of target" (Some "900 of 2\u{202f}200 eaten") (full_today ()).today;
  aside "no target" None (intake ~calories_kcal:900 ~meal_count:2 ());
  Alcotest.(check string)
    "protein" "62 / 140 g"
    (Ui_today_view.protein_text ~eaten:61.5 ~target:140.)

let test_today_window_row () =
  let hour = 3600. in
  let window status : Ui_today.eating_window =
    { status; hours_since_last_meal = None; opens = "12:00"; closes = "20:00" }
  in
  let check name expected ~now status =
    let row = Ui_today_view.window_row ~now (window status) in
    Alcotest.(
      check (pair (pair string string) (pair (pair string string) bool)))
      name expected
      ((row.label, row.value), ((row.from_, row.until), row.is_open));
    row.elapsed
  in
  (* Open 12:00-20:00, five hours to go: three of eight hours gone. *)
  let elapsed =
    check "open"
      (("Window closes 20:00", "5 h"), (("12:00", "20:00"), true))
      ~now:0.
      (Open_until (5. *. hour))
  in
  Alcotest.(check (float 1e-9)) "open elapsed" (3. /. 8.) elapsed;
  (* Fasting 20:00-12:00, four hours to go: twelve of sixteen gone. *)
  let elapsed =
    check "fasting"
      (("Fasting until 12:00", "4 h"), (("20:00", "12:00"), false))
      ~now:0.
      (Closed_until (4. *. hour))
  in
  Alcotest.(check (float 1e-9)) "fasting elapsed" (12. /. 16.) elapsed;
  (* The context is older than the clock: the window closed an hour ago. *)
  let elapsed =
    check "closed since"
      (("Fasting until 12:00", "15 h"), (("20:00", "12:00"), false))
      ~now:(6. *. hour)
      (Open_until (5. *. hour))
  in
  Alcotest.(check (float 1e-9)) "since elapsed" (1. /. 16.) elapsed

let showing_today () =
  let model, effects =
    Ui_today_page.update Ui_today_page.init
      (Host
         (Tool_result
            {
              is_error = false;
              structured_content = Some (parse full_context);
              text = "";
            }))
  in
  Alcotest.(check bool) "starts the clock" true (effects = [ Tick_after 0 ]);
  model

let test_today_page_clock () =
  let model = showing_today () in
  let today =
    match model.phase with Showing t -> t | _ -> Alcotest.fail "showing"
  in
  Alcotest.(check (float 0.))
    "context time first" today.now
    (Ui_today_page.now model today);
  let model, effects = Ui_today_page.update model (Tick 2e9) in
  Alcotest.(check bool)
    "keeps ticking" true
    (effects = [ Tick_after Ui_today_page.tick_ms ]);
  Alcotest.(check (float 0.)) "browser time" 2e9 (Ui_today_page.now model today);
  let _, effects =
    Ui_today_page.update model
      (Host
         (Tool_result
            {
              is_error = false;
              structured_content = Some (parse full_context);
              text = "";
            }))
  in
  Alcotest.(check int) "one clock only" 0 (List.length effects)

let test_today_page_after_logging () =
  (* Opened by record_meal: the result is the meal, so the page loads the day
     and shows the meal as just logged. *)
  let model, effects =
    Ui_today_page.update Ui_today_page.init
      (Host
         (Tool_result
            {
              is_error = false;
              structured_content =
                Some (parse (meal_json ~items:[ item "i1" "oats" 300 ]));
              text = "";
            }))
  in
  Alcotest.(check bool) "waits" true (model.phase = Waiting);
  Alcotest.(check (option string))
    "remembers the meal" (Some "m1")
    (Option.map (fun (meal : Ui_meal.meal) -> meal.id) model.logged);
  Alcotest.(check bool)
    "loads the day" true
    (effects = [ Call_tool (Load_day, "get_context", `Assoc []) ]);
  let shown, effects =
    Ui_today_page.update model
      (Host (Call_finished (Load_day, parse full_context)))
  in
  (match shown.phase with
  | Showing _ -> ()
  | _ -> Alcotest.fail "expected the day");
  Alcotest.(check bool) "starts the clock" true (effects = [ Tick_after 0 ]);
  Alcotest.(check bool) "still the meal" true (shown.logged <> None);
  let failed, _ =
    Ui_today_page.update model (Host (Call_failed (Load_day, "offline")))
  in
  match failed.phase with
  | Unavailable "offline" -> ()
  | _ -> Alcotest.fail "expected unavailable"

(* Trends page *)

let day ?kcal ?target ?weight date : Ui_trends.day =
  {
    date;
    calorie_target_kcal = target;
    meal_count = (if kcal = None then 0 else 2);
    calories_kcal = kcal;
    protein_g = None;
    mean_weight_kg = weight;
  }

let week =
  [
    day "2026-11-30" ~kcal:1850 ~target:2000 ~weight:81.6;
    day "2026-12-01" ~kcal:2100 ~target:2000;
    day "2026-12-02" ~target:2000 ~weight:81.4;
    day "2026-12-03" ~kcal:2300 ~target:2200;
  ]

let test_trends_text () =
  Alcotest.(check string)
    "date" "30 Nov"
    (Ui_trends_view.date_label "2026-11-30");
  Alcotest.(check string)
    "range" "30 Nov \u{2013} 6 Dec"
    (Ui_trends_view.range_label ~from_date:"2026-11-30" ~to_date:"2026-12-06");
  Alcotest.(check string)
    "one day" "1 Dec"
    (Ui_trends_view.range_label ~from_date:"2026-12-01" ~to_date:"2026-12-01");
  Alcotest.(check (option string))
    "average" (Some "2\u{202f}083")
    (Ui_trends_view.average_kcal week);
  Alcotest.(check (option string))
    "nothing" None
    (Ui_trends_view.average_kcal [ day "2026-12-01" ]);
  (* -150, +100 and +100 against each day's own target. *)
  let gap days =
    Option.map
      (fun ({ kcal; over } : Ui_trends_view.gap) -> (kcal, over))
      (Ui_trends_view.target_gap days)
  in
  Alcotest.(check (option (pair string bool)))
    "over"
    (Some ("17", true))
    (gap week);
  Alcotest.(check (option (pair string bool)))
    "under"
    (Some ("150", false))
    (gap [ day "2026-11-30" ~kcal:1850 ~target:2000 ]);
  Alcotest.(check (option (pair string bool)))
    "no targets" None
    (gap [ day "2026-12-01" ~kcal:1800 ]);
  ()

let test_trends_calorie_chart () =
  match Ui_trends_view.calorie_chart week with
  | None -> Alcotest.fail "expected a chart"
  | Some chart ->
      Alcotest.(check int) "rounded up past the highest day" 2500 chart.top_kcal;
      Alcotest.(check (list int))
        "round thousands" [ 2000; 1000 ]
        (List.map fst chart.gridlines);
      (* Each day is a shaded track up to its target, filled with what was
         eaten; a day with nothing logged is an empty track. *)
      Alcotest.(check int) "a bar per day" 4 (List.length chart.bars);
      Alcotest.(check (list (pair bool bool)))
        "track and fill"
        [ (true, true); (true, true); (true, false); (true, true) ]
        (List.map
           (fun (bar : Ui_trends_view.bar) ->
             (bar.track_top <> None, bar.fill_top <> None))
           chart.bars);
      Alcotest.(check (list bool))
        "over target"
        [ false; true; false; true ]
        (List.map
           (fun (bar : Ui_trends_view.bar) -> bar.over_target)
           chart.bars);
      (match chart.bars with
      | { track_top = Some track; fill_top = Some fill; _ } :: _ ->
          Alcotest.(check bool) "under target fills part way" true (fill > track)
      | _ -> Alcotest.fail "expected the first day filled");
      (match Ui_trends_view.calorie_chart [ day "2026-12-01" ~kcal:1800 ] with
      | Some { bars = [ { track_top = None; fill_top = Some _; _ } ]; _ } -> ()
      | _ -> Alcotest.fail "without a target, a fill and no track");
      List.iter
        (fun (bar : Ui_trends_view.bar) ->
          (* A week's bars fill most of their slot, so the gaps stay
             narrower than the bars. *)
          Alcotest.(check (float 0.01)) "a week's bars" 48. bar.width)
        chart.bars;
      Alcotest.(check bool)
        "no chart without meals" true
        (Ui_trends_view.calorie_chart [ day "2026-12-01" ~target:2000 ] = None)

let test_trends_axis () =
  (* 30 Nov 2026 is a Monday. *)
  Alcotest.(check (list (pair string bool)))
    "weekday initials"
    [ ("M", true); ("T", true); ("W", false); ("T", true) ]
    (List.map
       (fun (_, label, logged) -> (label, logged))
       (Ui_trends_view.axis_labels week));
  let month =
    List.init 14 (fun i -> day (Printf.sprintf "2026-12-%02d" (i + 1)))
  in
  Alcotest.(check (list string))
    "first, middle, last"
    [ "1 Dec"; "8 Dec"; "14 Dec" ]
    (List.map (fun (_, label, _) -> label) (Ui_trends_view.axis_labels month))

let test_trends_shapes () =
  Alcotest.(check string)
    "line" "M1 2L3 4.5"
    (Ui_chart.line_path [ (1., 2.); (3., 4.5) ]);
  Alcotest.(check string)
    "dots" "M1 2h0M3 4.5h0"
    (Ui_chart.dot_path [ (1., 2.); (3., 4.5) ]);
  Alcotest.(check string)
    "area down to the bottom" "M1 2L3 4.5L3 10L1 10Z"
    (Ui_chart.area_path ~bottom:10. [ (1., 2.); (3., 4.5) ]);
  Alcotest.(check string) "no area" "" (Ui_chart.area_path ~bottom:10. []);
  Alcotest.(check string)
    "bar with a rounded top" "M0 100V13A3 3 0 0 1 3 10H7A3 3 0 0 1 10 13V100Z"
    (Ui_chart.bar_path ~x:0. ~width:10. ~top:10. ~bottom:100.);
  (* 10 kcal over shows as a sliver of at least 3. *)
  match
    Ui_trends_view.calorie_chart [ day "2026-12-01" ~kcal:2010 ~target:2000 ]
  with
  | Some { bars = [ { fill_top = Some top; track_top = Some target_y; _ } ]; _ }
    ->
      Alcotest.(check bool) "visible" true (target_y -. top >= 3.)
  | _ -> Alcotest.fail "expected one bar"

let inside ~height (x, y) =
  0. <= x && x <= Ui_chart.plot_width && 0. <= y && y <= height

let%hegel_test bars_stay_inside_the_plot tc =
  let kcal = optional (integers ~min_value:0 ~max_value:20000 ())
  and target = optional (integers ~min_value:1 ~max_value:20000 ()) in
  let days =
    draw tc (lists (tuples2 kcal target) ~min_size:1 ~max_size:120 ())
    |> List.map (fun (kcal, target) -> day ?kcal ?target "2026-12-01")
  in
  match Ui_trends_view.calorie_chart days with
  | None ->
      assert (
        List.for_all (fun (d : Ui_trends.day) -> d.calories_kcal = None) days)
  | Some chart ->
      let height = chart.height in
      List.iter
        (fun (bar : Ui_trends_view.bar) ->
          assert (bar.width > 0.);
          assert (bar.track_top <> None || bar.fill_top <> None);
          assert (inside ~height (bar.x +. bar.width, height));
          Option.iter
            (fun y -> assert (inside ~height (bar.x, y)))
            bar.track_top;
          Option.iter (fun y -> assert (inside ~height (bar.x, y))) bar.fill_top)
        chart.bars

let test_trends_page_shows_days () =
  let model =
    Ui_trends_page.update Ui_trends_page.init
      (Host
         (Tool_result
            {
              is_error = false;
              structured_content =
                Some
                  (parse
                     {|{"from_date": "2026-12-01", "to_date": "2026-12-01",
                        "timezone": "UTC", "days": []}|});
              text = "";
            }))
  in
  (match model with
  | Showing { from_date = "2026-12-01"; days = []; _ } -> ()
  | _ -> Alcotest.fail "expected the range");
  match
    Ui_trends_page.update Ui_trends_page.init
      (Host
         (Tool_result
            {
              is_error = false;
              structured_content = Some (parse {|{"weights": []}|});
              text = "";
            }))
  with
  | Unavailable _ -> ()
  | _ -> Alcotest.fail "expected the result refused"

(* Host protocol *)

let member name = function
  | `Assoc fields -> (
      match List.assoc_opt name fields with
      | Some value -> value
      | None -> Alcotest.fail ("no " ^ name))
  | _ -> Alcotest.fail ("not an object looking for " ^ name)

let has_member name = function
  | `Assoc fields -> List.mem_assoc name fields
  | _ -> false

let json =
  Alcotest.testable (Yojson.Safe.pretty_print ?std:None) Yojson.Safe.equal

let response ?(result = `Assoc []) id =
  `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ]

let error_response id message =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", id);
      ("error", `Assoc [ ("code", `Int (-32000)); ("message", `String message) ]);
    ]

let notification ?(params = `Assoc []) method_ =
  `Assoc
    [
      ("jsonrpc", `String "2.0"); ("method", `String method_); ("params", params);
    ]

let host_request id method_ =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", id);
      ("method", `String method_);
      ("params", `Assoc []);
    ]

let initialize_result =
  parse
    {|{"protocolVersion": "2026-01-26", "hostInfo": {"name": "host", "version": "1"},
       "hostCapabilities": {},
       "hostContext": {"theme": "dark", "timeZone": "Europe/Stockholm",
                       "locale": "sv-SE",
                       "styles": {"variables": {"--color-text-primary": "#eee",
                                                "--font-sans": null}},
                       "safeAreaInsets": {"top": 0, "right": 0, "bottom": 20, "left": 0},
                       "platform": "web"}}|}

let ready_session () =
  let session, sent =
    Ui_session.start ~tools:[] ~name:"kcal-test" ~version:"1"
  in
  match sent with
  | [ initialize ] ->
      let session, _, _ =
        Ui_session.receive session
          (response ~result:initialize_result (member "id" initialize))
      in
      session
  | _ -> Alcotest.fail "expected one initialize request"

let test_handshake () =
  let session, sent =
    Ui_session.start ~tools:[] ~name:"kcal-test" ~version:"1"
  in
  Alcotest.(check bool) "not ready" false (Ui_session.is_ready session);
  let initialize =
    match sent with
    | [ message ] -> message
    | _ -> Alcotest.fail "expected one message"
  in
  Alcotest.check json "method" (`String "ui/initialize")
    (member "method" initialize);
  let params = member "params" initialize in
  Alcotest.check json "protocol version" (`String "2026-01-26")
    (member "protocolVersion" params);
  Alcotest.check json "app name" (`String "kcal-test")
    (member "name" (member "appInfo" params));
  Alcotest.(check bool)
    "app capabilities" true
    (has_member "appCapabilities" params);
  let session, sent, events =
    Ui_session.receive session
      (response ~result:initialize_result (member "id" initialize))
  in
  Alcotest.(check bool) "ready" true (Ui_session.is_ready session);
  (match sent with
  | [ initialized ] ->
      Alcotest.check json "initialized" (`String "ui/notifications/initialized")
        (member "method" initialized);
      Alcotest.(check bool) "a notification" false (has_member "id" initialized)
  | _ -> Alcotest.fail "expected the initialized notification");
  match events with
  | [ Ready context ] ->
      Alcotest.(check bool) "theme" true (context.theme = Some Dark);
      Alcotest.(check (option string))
        "zone" (Some "Europe/Stockholm") context.time_zone;
      Alcotest.(check (list (pair string string)))
        "variables"
        [ ("--color-text-primary", "#eee") ]
        context.variables;
      Alcotest.(check bool)
        "insets" true
        (match context.safe_area_insets with
        | Some { bottom = 20.; _ } -> true
        | _ -> false)
  | _ -> Alcotest.fail "expected Ready"

let test_failed_handshake () =
  let session, sent =
    Ui_session.start ~tools:[] ~name:"kcal-test" ~version:"1"
  in
  let id = member "id" (List.hd sent) in
  let session, sent, events =
    Ui_session.receive session (error_response id "unsupported")
  in
  Alcotest.(check bool) "not ready" false (Ui_session.is_ready session);
  Alcotest.(check int) "nothing sent" 0 (List.length sent);
  match events with
  | [ Protocol_error message ] ->
      Alcotest.(check bool)
        "names the host's message" true
        (contains message ~fragment:"unsupported")
  | _ -> Alcotest.fail "expected a protocol error"

let test_tool_result_notification () =
  let _, sent, events =
    Ui_session.receive (ready_session ())
      (notification "ui/notifications/tool-result"
         ~params:
           (parse
              {|{"content": [{"type": "text", "text": "a"}, {"type": "image", "data": ""},
                             {"type": "text", "text": "b"}],
                 "structuredContent": {"deleted": true}}|}))
  in
  Alcotest.(check int) "nothing sent" 0 (List.length sent);
  match events with
  | [
   Tool_result { is_error = false; structured_content = Some content; text };
  ] ->
      Alcotest.check json "content" (parse {|{"deleted": true}|}) content;
      Alcotest.(check string) "text" "a\nb" text
  | _ -> Alcotest.fail "expected a tool result"

let test_tool_input_and_cancel () =
  let session = ready_session () in
  let _, _, events =
    Ui_session.receive session
      (notification "ui/notifications/tool-input"
         ~params:(parse {|{"arguments": {"id": "m1"}}|}))
  in
  (match events with
  | [ Tool_input arguments ] ->
      Alcotest.check json "arguments" (parse {|{"id": "m1"}|}) arguments
  | _ -> Alcotest.fail "expected tool input");
  let _, _, events =
    Ui_session.receive session
      (notification "ui/notifications/tool-cancelled"
         ~params:(parse {|{"reason": "user stopped"}|}))
  in
  match events with
  | [ Tool_cancelled (Some "user stopped") ] -> ()
  | _ -> Alcotest.fail "expected a cancellation"

let test_host_context_merges () =
  let session, _, events =
    Ui_session.receive (ready_session ())
      (notification "ui/notifications/host-context-changed"
         ~params:
           (parse
              {|{"theme": "light",
                 "styles": {"variables": {"--color-background-primary": "#fff"}}}|}))
  in
  match events with
  | [ Context_changed context ] ->
      Alcotest.(check bool) "theme replaced" true (context.theme = Some Light);
      Alcotest.(check (option string))
        "zone kept" (Some "Europe/Stockholm") context.time_zone;
      Alcotest.(check (list (pair string string)))
        "variables merged"
        [
          ("--color-text-primary", "#eee");
          ("--color-background-primary", "#fff");
        ]
        context.variables;
      Alcotest.(check bool)
        "stored" true
        ((Ui_session.host_context session).theme = Some Light)
  | _ -> Alcotest.fail "expected a context change"

let test_teardown_is_answered () =
  let _, sent, events =
    Ui_session.receive (ready_session ())
      (host_request (`String "t1") "ui/resource-teardown")
  in
  Alcotest.(check (list json)) "empty result" [ response (`String "t1") ] sent;
  Alcotest.(check bool) "event" true (events = [ Teardown ])

let test_unknown_messages () =
  let session = ready_session () in
  let _, sent, events =
    Ui_session.receive session (host_request (`Int 9) "ui/something-new")
  in
  Alcotest.(check int) "no events" 0 (List.length events);
  (match sent with
  | [ reply ] ->
      Alcotest.check json "same id" (`Int 9) (member "id" reply);
      Alcotest.check json "method not found" (`Int (-32601))
        (member "code" (member "error" reply))
  | _ -> Alcotest.fail "expected an error reply");
  let _, sent, events =
    Ui_session.receive session (notification "ui/notifications/something-new")
  in
  Alcotest.(check int)
    "notification ignored" 0
    (List.length sent + List.length events);
  let _, sent, events = Ui_session.receive session (`List []) in
  Alcotest.(check int) "nothing sent" 0 (List.length sent);
  match events with
  | [ Protocol_error _ ] -> ()
  | _ -> Alcotest.fail "expected a protocol error"

let test_tool_calls_resolve_by_id () =
  let session = ready_session () in
  let session, first =
    Ui_session.call_tool session "first" ~name:"delete_meal"
      ~arguments:(parse {|{"id": "m1"}|})
  in
  let session, second =
    Ui_session.call_tool session "second" ~name:"delete_meal_item"
      ~arguments:(parse {|{"id": "i1"}|})
  in
  let session, third =
    Ui_session.call_tool session "third" ~name:"record_weight"
      ~arguments:(parse {|{"weight_kg": 81}|})
  in
  Alcotest.check json "method" (`String "tools/call") (member "method" first);
  Alcotest.check json "name" (`String "delete_meal")
    (member "name" (member "params" first));
  Alcotest.check json "arguments" (parse {|{"id": "m1"}|})
    (member "arguments" (member "params" first));
  let ids = List.map (member "id") [ first; second; third ] in
  Alcotest.(check int)
    "distinct ids" 3
    (List.length (List.sort_uniq compare ids));
  let receive session message =
    let session, _, events = Ui_session.receive session message in
    (session, events)
  in
  let session, events =
    receive session
      (response (member "id" second)
         ~result:
           (parse
              {|{"content": [{"type": "text", "text": "no such item"}], "isError": true}|}))
  in
  Alcotest.(check bool)
    "tool error" true
    (events = [ Call_failed ("second", "no such item") ]);
  let session, events =
    receive session
      (response (member "id" first)
         ~result:
           (parse
              {|{"content": [{"type": "text", "text": "{}"}],
                 "structuredContent": {"deleted": true}}|}))
  in
  Alcotest.(check bool)
    "success" true
    (events = [ Call_finished ("first", parse {|{"deleted": true}|}) ]);
  let session, events =
    receive session (error_response (member "id" third) "forbidden")
  in
  Alcotest.(check bool)
    "rpc error" true
    (events = [ Call_failed ("third", "forbidden") ]);
  let session, events = receive session (response (member "id" first)) in
  Alcotest.(check int) "answered twice" 0 (List.length events);
  let _, events = receive session (response (`Int 999)) in
  Alcotest.(check int) "unknown id" 0 (List.length events)

let test_calls_need_a_ready_session () =
  let session, _ = Ui_session.start ~tools:[] ~name:"kcal-test" ~version:"1" in
  Alcotest.check_raises "tool call"
    (Invalid_argument "Ui_session.call_tool: the session is not ready")
    (fun () ->
      ignore
        (Ui_session.call_tool session () ~name:"get_meal" ~arguments:(`Assoc [])));
  Alcotest.check_raises "model context"
    (Invalid_argument
       "Ui_session.update_model_context: the session is not ready") (fun () ->
      ignore (Ui_session.update_model_context session ~text:"x"))

let test_model_context_updates () =
  let session = ready_session () in
  let session, request =
    Ui_session.update_model_context session ~text:"User deleted the meal."
  in
  Alcotest.check json "method" (`String "ui/update-model-context")
    (member "method" request);
  Alcotest.check json "content"
    (parse {|[{"type": "text", "text": "User deleted the meal."}]|})
    (member "content" (member "params" request));
  let _, _, events =
    Ui_session.receive session (response (member "id" request))
  in
  Alcotest.(check int) "accepted quietly" 0 (List.length events);
  let _, _, events =
    Ui_session.receive session
      (error_response (member "id" request) "too large")
  in
  match events with
  | [ Protocol_error _ ] -> ()
  | _ -> Alcotest.fail "expected a protocol error"

let refresh_tool : Ui_session.app_tool =
  {
    name = "refresh";
    title = "Refresh the card";
    description = "Show the latest data in this card.";
  }

let test_app_tools_are_declared () =
  let _, sent =
    Ui_session.start ~tools:[ refresh_tool ] ~name:"kcal-test" ~version:"1"
  in
  let capabilities =
    member "appCapabilities" (member "params" (List.hd sent))
  in
  Alcotest.check json "tools capability"
    (parse {|{"listChanged": true}|})
    (member "tools" capabilities);
  let _, sent = Ui_session.start ~tools:[] ~name:"kcal-test" ~version:"1" in
  Alcotest.(check bool)
    "no tools, no capability" false
    (has_member "tools"
       (member "appCapabilities" (member "params" (List.hd sent))))

let ready_session_with_tools () =
  let session, sent =
    Ui_session.start ~tools:[ refresh_tool ] ~name:"kcal-test" ~version:"1"
  in
  let session, _, _ =
    Ui_session.receive session
      (response ~result:initialize_result (member "id" (List.hd sent)))
  in
  session

let test_app_tools_are_listed () =
  let _, sent, events =
    Ui_session.receive
      (ready_session_with_tools ())
      (host_request (`Int 4) "tools/list")
  in
  Alcotest.(check int) "no events" 0 (List.length events);
  Alcotest.(check (list json))
    "the list"
    [
      response (`Int 4)
        ~result:
          (parse
             {|{"tools": [{"name": "refresh", "title": "Refresh the card",
                           "description": "Show the latest data in this card.",
                           "inputSchema": {"type": "object", "properties": {}}}]}|});
    ]
    sent

let test_app_tools_can_change () =
  let session, sent =
    Ui_session.offer_tools
      (ready_session_with_tools ())
      [ { refresh_tool with description = "Show meal m1 again." } ]
  in
  Alcotest.check json "the host is told"
    (parse {|{"jsonrpc": "2.0", "method": "notifications/tools/list_changed"}|})
    sent;
  let _, sent, _ =
    Ui_session.receive session (host_request (`Int 5) "tools/list")
  in
  match sent with
  | [ reply ] ->
      Alcotest.check json "the new description" (`String "Show meal m1 again.")
        (member "description"
           (match member "tools" (member "result" reply) with
           | `List [ tool ] -> tool
           | _ -> Alcotest.fail "expected one tool"))
  | _ -> Alcotest.fail "expected the list"

let call_request id name =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", id);
      ("method", `String "tools/call");
      ("params", `Assoc [ ("name", `String name); ("arguments", `Assoc []) ]);
    ]

let test_app_tool_calls_reach_the_page () =
  let session = ready_session_with_tools () in
  let _, sent, events =
    Ui_session.receive session (call_request (`String "c1") "refresh")
  in
  Alcotest.(check int) "answered later" 0 (List.length sent);
  (match events with
  | [ App_tool_called (call, "refresh") ] ->
      Alcotest.check json "answer"
        (response (`String "c1")
           ~result:
             (parse
                {|{"content": [{"type": "text", "text": "Shown."}], "isError": false}|}))
        (Ui_session.answer call ~text:"Shown." ~is_error:false)
  | _ -> Alcotest.fail "expected the call");
  let _, sent, events =
    Ui_session.receive session (call_request (`Int 7) "launch")
  in
  Alcotest.(check int) "no event" 0 (List.length events);
  match sent with
  | [ reply ] ->
      Alcotest.check json "same id" (`Int 7) (member "id" reply);
      Alcotest.check json "tool error" (`Bool true)
        (member "isError" (member "result" reply))
  | _ -> Alcotest.fail "expected an error result"

let app_call name =
  match
    Ui_session.receive
      (ready_session_with_tools ())
      (call_request (`String "c1") name)
  with
  | _, _, [ App_tool_called (call, _) ] -> call
  | _ -> Alcotest.fail "expected the call"

let answers effects =
  List.map
    (function
      | Ui_meal_page.Answer { text; is_error; _ } -> (text, is_error)
      | _ -> Alcotest.fail "expected only answers")
    effects

let test_meal_card_refreshes_when_asked () =
  let refresh model =
    Ui_meal_page.update model
      (Host (App_tool_called (app_call "refresh", "refresh")))
  in
  let model, effects = refresh (showing ()) in
  Alcotest.(check bool)
    "reads the meal again" true
    (effects
    = [ Call_tool (Reload, "get_meal", `Assoc [ ("id", `String "m1") ]) ]);
  Alcotest.(check bool) "busy" true (Ui_meal_page.busy model);
  let model, effects = refresh model in
  Alcotest.(check int) "one read for both calls" 0 (List.length effects);
  let model, effects =
    Ui_meal_page.update model
      (Host
         (Call_finished
            (Reload, parse (meal_json ~items:[ item "i1" "oats" 300 ]))))
  in
  (match answers effects with
  | [ (text, false); (again, false) ] ->
      Alcotest.(check string) "same answer" text again;
      Alcotest.(check bool)
        "says what is shown" true
        (contains text ~fragment:"oats (300 kcal)")
  | _ -> Alcotest.fail "expected both calls answered");
  Alcotest.(check bool) "idle" false (Ui_meal_page.busy model);
  match model.phase with
  | Showing meal -> Alcotest.(check int) "new items" 1 (List.length meal.items)
  | _ -> Alcotest.fail "expected the new meal"

let test_meal_card_refresh_failures () =
  let refresh model =
    Ui_meal_page.update model
      (Host (App_tool_called (app_call "refresh", "refresh")))
  in
  let model, _ = refresh (showing ()) in
  let model, effects =
    Ui_meal_page.update model (Host (Call_failed (Reload, "offline")))
  in
  (match answers effects with
  | [ (text, true) ] ->
      Alcotest.(check bool) "names why" true (contains text ~fragment:"offline")
  | _ -> Alcotest.fail "expected an error answer");
  (match model.phase with
  | Showing meal -> Alcotest.(check int) "kept" 2 (List.length meal.items)
  | _ -> Alcotest.fail "expected the meal kept");
  let model, _ = refresh (showing ()) in
  let model, effects =
    Ui_meal_page.update model
      (Host (Call_failed (Reload, Ui_meal_page.missing_meal)))
  in
  (match answers effects with
  | [ (text, false) ] ->
      Alcotest.(check bool)
        "says deleted" true
        (contains text ~fragment:"deleted")
  | _ -> Alcotest.fail "expected the deletion reported");
  (match model.phase with
  | Deleted meal -> Alcotest.(check string) "the meal" "m1" meal.id
  | _ -> Alcotest.fail "expected the meal shown as deleted");
  let _, effects = refresh Ui_meal_page.init in
  (match answers effects with
  | [ (_, true) ] -> ()
  | _ -> Alcotest.fail "nothing loaded yet");
  let saving, _ = Ui_meal_page.update (showing ()) (Press_remove "i1") in
  let saving, _ = Ui_meal_page.update saving (Press_remove "i1") in
  let _, effects = refresh saving in
  match answers effects with
  | [ (_, true) ] -> ()
  | _ -> Alcotest.fail "expected an error while saving"

let test_size_changed () =
  Alcotest.check json "notification"
    (parse
       {|{"jsonrpc": "2.0", "method": "ui/notifications/size-changed",
          "params": {"width": 640, "height": 480}}|})
    (Ui_session.size_changed ~width:640 ~height:480)

(* However the host orders, repeats or invents responses, each call gets
   exactly one outcome. *)
let%hegel_test every_call_finishes_exactly_once tc =
  let count = draw tc (integers ~min_value:1 ~max_value:20 ()) in
  let session, requests =
    List.fold_left
      (fun (session, requests) tag ->
        let session, request =
          Ui_session.call_tool session tag ~name:"get_meal"
            ~arguments:(`Assoc [])
        in
        (session, member "id" request :: requests))
      (ready_session (), [])
      (List.init count Fun.id)
  in
  let pool = Array.of_list requests in
  let picks =
    draw tc
      (lists
         (integers ~min_value:0 ~max_value:(count + 2) ())
         ~min_size:0 ~max_size:60 ())
  in
  (* Every call answered at least once, after an arbitrary prefix. *)
  let order = picks @ List.init count Fun.id in
  let outcomes = Hashtbl.create count in
  let _ =
    List.fold_left
      (fun session pick ->
        let id = if pick < count then pool.(pick) else `Int (10_000 + pick) in
        let message =
          if pick mod 2 = 0 then
            response id
              ~result:(parse {|{"content": [], "structuredContent": {}}|})
          else error_response id "failed"
        in
        let session, _, events = Ui_session.receive session message in
        List.iter
          (function
            | Ui_session.Call_finished (tag, _) | Call_failed (tag, _) ->
                Hashtbl.replace outcomes tag
                  (1 + Option.value (Hashtbl.find_opt outcomes tag) ~default:0)
            | _ -> ())
          events;
        session)
      session order
  in
  for tag = 0 to count - 1 do
    assert (Hashtbl.find_opt outcomes tag = Some 1)
  done

let () =
  Alcotest.run "ui_core"
    [
      ( "decode",
        [
          Alcotest.test_case "number accepts integers" `Quick
            test_number_accepts_integers;
          Alcotest.test_case "errors name the path" `Quick
            test_errors_name_the_path;
        ] );
      ( "time",
        [
          Alcotest.test_case "timestamps" `Quick test_timestamps;
          Alcotest.test_case "countdown" `Quick test_countdown;
        ] );
      ("format", [ Alcotest.test_case "formatting" `Quick test_formatting ]);
      ( "today",
        [
          Alcotest.test_case "without records" `Quick test_today_without_records;
          Alcotest.test_case "with records" `Quick test_today_with_records;
          Alcotest.test_case "closed window" `Quick test_today_closed_window;
          Alcotest.test_case "names a bad field" `Quick
            test_today_names_a_bad_field;
        ] );
      ("trends", [ Alcotest.test_case "days" `Quick test_trends_days ]);
      ( "meal",
        [
          Alcotest.test_case "meal" `Quick test_meal;
          Alcotest.test_case "revisions" `Quick test_meal_revisions;
          Alcotest.test_case "deleted" `Quick test_meal_deleted;
        ] );
      ( "action",
        [
          Alcotest.test_case "safe action calls once" `Quick
            test_safe_action_calls_once;
          Alcotest.test_case "destructive action confirms" `Quick
            test_destructive_action_confirms;
          Alcotest.test_case "confirmation expires" `Quick
            test_confirmation_expires;
          Alcotest.test_case "failure allows retry" `Quick
            test_failure_allows_retry;
        ] );
      ( "meal page",
        [
          Alcotest.test_case "text" `Quick test_meal_text;
          Alcotest.test_case "model context text" `Quick test_meal_context_text;
          Alcotest.test_case "shows results" `Quick test_meal_page_shows_results;
          Alcotest.test_case "removes an item" `Quick
            test_meal_page_removes_an_item;
          Alcotest.test_case "failed removal" `Quick
            test_meal_page_failed_removal;
          Alcotest.test_case "deletes the meal" `Quick
            test_meal_page_deletes_the_meal;
          Alcotest.test_case "show all" `Quick test_meal_page_show_all;
          Alcotest.test_case "edit toggle" `Quick test_meal_page_edit_toggle;
        ] );
      ( "today page",
        [
          Alcotest.test_case "hero" `Quick test_today_hero;
          Alcotest.test_case "window row" `Quick test_today_window_row;
          Alcotest.test_case "clock" `Quick test_today_page_clock;
          Alcotest.test_case "after logging a meal" `Quick
            test_today_page_after_logging;
        ] );
      ( "trends page",
        [
          Alcotest.test_case "text" `Quick test_trends_text;
          Alcotest.test_case "calorie chart" `Quick test_trends_calorie_chart;
          Alcotest.test_case "axis" `Quick test_trends_axis;
          Alcotest.test_case "weight charts" `Quick test_trends_shapes;
          Alcotest.test_case "bars stay inside the plot" `Quick
            bars_stay_inside_the_plot;
          Alcotest.test_case "shows days" `Quick test_trends_page_shows_days;
        ] );
      ( "protocol",
        [
          Alcotest.test_case "handshake" `Quick test_handshake;
          Alcotest.test_case "failed handshake" `Quick test_failed_handshake;
          Alcotest.test_case "tool result notification" `Quick
            test_tool_result_notification;
          Alcotest.test_case "tool input and cancel" `Quick
            test_tool_input_and_cancel;
          Alcotest.test_case "host context merges" `Quick
            test_host_context_merges;
          Alcotest.test_case "teardown is answered" `Quick
            test_teardown_is_answered;
          Alcotest.test_case "unknown messages" `Quick test_unknown_messages;
          Alcotest.test_case "tool calls resolve by id" `Quick
            test_tool_calls_resolve_by_id;
          Alcotest.test_case "calls need a ready session" `Quick
            test_calls_need_a_ready_session;
          Alcotest.test_case "model context updates" `Quick
            test_model_context_updates;
          Alcotest.test_case "app tools are declared" `Quick
            test_app_tools_are_declared;
          Alcotest.test_case "app tools are listed" `Quick
            test_app_tools_are_listed;
          Alcotest.test_case "app tools can change" `Quick
            test_app_tools_can_change;
          Alcotest.test_case "app tool calls reach the page" `Quick
            test_app_tool_calls_reach_the_page;
          Alcotest.test_case "meal card refreshes when asked" `Quick
            test_meal_card_refreshes_when_asked;
          Alcotest.test_case "meal card refresh failures" `Quick
            test_meal_card_refresh_failures;
          Alcotest.test_case "size changed" `Quick test_size_changed;
          Alcotest.test_case "every call finishes exactly once" `Quick
            every_call_finishes_exactly_once;
        ] );
      ( "chart",
        [
          Alcotest.test_case "domain" `Quick test_domain;
          Alcotest.test_case "segments split at gaps" `Quick
            test_segments_split_at_gaps;
          Alcotest.test_case "any domain holds its values" `Quick
            any_domain_holds_its_values;
          Alcotest.test_case "any point lands inside the plot" `Quick
            any_point_lands_inside_the_plot;
          Alcotest.test_case "any scale keeps order" `Quick
            any_scale_keeps_order;
          Alcotest.test_case "missing values never become points" `Quick
            missing_values_never_become_points;
        ] );
    ]

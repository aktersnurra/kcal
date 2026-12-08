open Hegel

let parse = Yojson.Safe.from_string

let decoded decode text =
  match decode (parse text) with
  | Ok value -> value
  | Error error -> Alcotest.fail (Ui_decode.error_to_string error)

let weigh_in ?(source = "manual") id measured_at weight_kg : Ui_weight.weigh_in
    =
  { id; measured_at; weight_kg; source }

(* Time *)

let test_rfc3339 () =
  Alcotest.(check string) "epoch" "1970-01-01T00:00:00Z" (Ui_time.to_rfc3339 0.);
  Alcotest.(check string)
    "a time" "2025-12-06T10:00:00Z"
    (Ui_time.to_rfc3339 1_765_015_200.);
  Alcotest.(check string)
    "leap day" "2024-02-29T00:00:00Z"
    (Ui_time.to_rfc3339 1_709_164_800.);
  Alcotest.(check string)
    "fraction dropped" "2025-12-06T10:00:00Z"
    (Ui_time.to_rfc3339 1_765_015_200.7)

let%hegel_test rfc3339_round_trips tc =
  let seconds = draw tc (integers ~min_value:0 ~max_value:7_258_118_399 ()) in
  let seconds = float_of_int seconds in
  assert (Ui_time.of_rfc3339 (Ui_time.to_rfc3339 seconds) = Some seconds)

(* Decoding *)

let weigh_in_json id day kg source =
  Printf.sprintf
    {|{"id": "%s", "measured_at": "2026-12-0%dT06:00:00Z", "weight_kg": %g,
       "source": "%s", "created_at": "2026-12-01T06:00:00Z",
       "updated_at": "2026-12-01T06:00:00Z"}|}
    id day kg source

let test_decode () =
  (match
     decoded Ui_weight.decode
       (Printf.sprintf {|{"weights": [%s], "target_weight_kg": 78.5}|}
          (weigh_in_json "w1" 6 81.2 "withings"))
   with
  | {
   weights = [ { id = "w1"; source = "withings"; weight_kg; _ } ];
   target_kg = Some 78.5;
  } ->
      Alcotest.(check (float 0.)) "kg" 81.2 weight_kg
  | _ -> Alcotest.fail "expected one weigh-in and the target");
  (match
     decoded Ui_weight.decode {|{"weights": [], "target_weight_kg": null}|}
   with
  | { weights = []; target_kg = None } -> ()
  | _ -> Alcotest.fail "expected no target");
  (* One weigh-in, as record_weight returns, opens no card. *)
  (match Ui_weight.decode (parse (weigh_in_json "w9" 8 80.9 "manual")) with
  | Ok _ -> Alcotest.fail "expected a decoding error"
  | Error _ -> ());
  match Ui_weight.decode (parse {|{"meals": []}|}) with
  | Ok _ -> Alcotest.fail "expected a decoding error"
  | Error _ -> ()

(* Text and chart *)

let test_text () =
  let weights = [ weigh_in "w1" 0. 83.; weigh_in "w2" 86400. 81.2 ] in
  Alcotest.(check (option (float 1e-9)))
    "first to last"
    (Some (81.2 -. 83.))
    (Ui_weight_view.change weights);
  Alcotest.(check bool)
    "one weigh-in has no change" true
    (Ui_weight_view.change [ weigh_in "w1" 0. 83. ] = None);
  Alcotest.(check (list (option string)))
    "only Withings is named" [ Some "Withings"; None ]
    (List.map Ui_weight_view.source_note [ "withings"; "manual" ]);
  (* The change is coloured by whether it heads for the target. *)
  let heading target = Ui_weight_view.heading ~target weights in
  Alcotest.(check bool) "losing toward" true (heading 78. = Some Toward);
  Alcotest.(check bool) "losing away" true (heading 85. = Some Away);
  Alcotest.(check bool)
    "one weigh-in has no heading" true
    (Ui_weight_view.heading ~target:78. [ weigh_in "w1" 0. 83. ] = None);
  Alcotest.(check bool)
    "as far as before" true
    (Ui_weight_view.heading ~target:82.
       [ weigh_in "w1" 0. 83.; weigh_in "w2" 86400. 81. ]
    = None);
  Alcotest.(check string)
    "context" "The user deleted weigh-in w2 (81.2 kg)."
    (Ui_weight_view.deleted_context (weigh_in "w2" 0. 81.2))

let day = 86400.

let test_trend () =
  let steady =
    List.init 5 (fun i ->
        weigh_in (string_of_int i) (float_of_int i *. day) 80.)
  in
  Alcotest.(check (list (float 1e-9)))
    "steady stays put"
    [ 80.; 80.; 80.; 80.; 80. ]
    (List.map snd (Ui_weight_view.trend steady));
  (* It starts from the first three, and one heavy reading moves it only part
     of the way. *)
  match
    List.map snd
      (Ui_weight_view.trend
         [
           weigh_in "a" 0. 79.;
           weigh_in "b" day 80.;
           weigh_in "c" (2. *. day) 81.;
           weigh_in "d" (3. *. day) 84.;
         ])
  with
  | [ first; _; _; last ] ->
      Alcotest.(check (float 1e-9)) "starts at their mean" 80. first;
      Alcotest.(check bool) "smoothed" true (80. < last && last < 82.)
  | _ -> Alcotest.fail "expected a point per weigh-in"

let test_visible_rows () =
  let weights =
    List.init 6 (fun i ->
        weigh_in ("w" ^ string_of_int i) (float_of_int i *. day) 80.)
  in
  let ids rows = List.map (fun (w : Ui_weight.weigh_in) -> w.id) rows in
  Alcotest.(check (list string))
    "latest three, newest first" [ "w5"; "w4"; "w3" ]
    (ids (Ui_weight_view.visible ~show_all:false weights));
  Alcotest.(check int)
    "all" 6
    (List.length (Ui_weight_view.visible ~show_all:true weights))

let test_chart () =
  match
    Ui_weight_view.chart [ weigh_in "w1" 0. 83.; weigh_in "w2" 86400. 81.2 ]
  with
  | Some { dots = [ (x1, y1); (x2, y2) ]; ticks; _ } ->
      Alcotest.(check bool) "oldest left" true (x1 < x2);
      Alcotest.(check bool) "heavier higher" true (y1 < y2);
      Alcotest.(check (list int))
        "round kilograms" [ 84; 83; 82; 81 ] (List.map fst ticks)
  | _ -> Alcotest.fail "expected two dots"

let test_chart_line () =
  let weights n =
    List.init n (fun i ->
        weigh_in (string_of_int i)
          (float_of_int i *. day)
          (if i mod 2 = 0 then 80. else 81.))
  in
  let straight chart =
    match chart with
    | Some ({ dots; line; _ } : Ui_chart.weight_chart) -> dots = line
    | None -> Alcotest.fail "expected a chart"
  in
  Alcotest.(check bool)
    "through the readings while few" true
    (straight (Ui_weight_view.chart (weights 9)));
  Alcotest.(check bool)
    "a trend once there are ten" false
    (straight (Ui_weight_view.chart (weights 10)))

let test_ticks () =
  let kg values = List.map fst (Ui_chart.kg_ticks values) in
  Alcotest.(check (list int)) "at least 2 kg" [ 82; 81; 80 ] (kg [ 80.9; 81.1 ]);
  Alcotest.(check (list int))
    "wide ranges step by 5" [ 95; 90; 85; 80 ]
    (kg [ 81.; 94. ])

let%hegel_test weigh_ins_stay_inside_the_plot tc =
  let entry =
    tuples2
      (floats ~min_value:0. ~max_value:2e9 ())
      (floats ~min_value:20. ~max_value:400. ())
  in
  let weights =
    draw tc (lists entry ~min_size:1 ~max_size:60 ())
    |> List.sort compare
    |> List.mapi (fun i (at, kg) -> weigh_in (string_of_int i) at kg)
  in
  match Ui_weight_view.chart weights with
  | None -> assert false
  | Some chart ->
      assert (List.length chart.dots = List.length weights);
      assert (List.length chart.ticks >= 2);
      List.iter
        (fun (x, y) ->
          assert (0. <= x && x <= Ui_chart.plot_width);
          assert (0. <= y && y <= chart.height))
        (chart.dots @ chart.line)

(* Page *)

let result json : Ui_weight_page.tag Ui_session.event =
  Tool_result
    { is_error = false; structured_content = Some (parse json); text = "" }

let two_weigh_ins =
  Printf.sprintf {|{"weights": [%s, %s], "target_weight_kg": 78.5}|}
    (weigh_in_json "w1" 1 82. "manual")
    (weigh_in_json "w2" 2 81.5 "withings")

let shown (model : Ui_weight_page.model) =
  match model.phase with
  | Showing weights -> List.map (fun (w : Ui_weight.weigh_in) -> w.id) weights
  | _ -> Alcotest.fail "expected weigh-ins"

let test_page_shows_a_list () =
  let model, effects =
    Ui_weight_page.update Ui_weight_page.init (Host (result two_weigh_ins))
  in
  Alcotest.(check (list string)) "weigh-ins" [ "w1"; "w2" ] (shown model);
  Alcotest.(check (option (float 0.))) "target" (Some 78.5) model.target_kg;
  Alcotest.(check int) "no calls" 0 (List.length effects)

let test_page_shows_all () =
  let model = fst Ui_weight_page.(update init (Host (result two_weigh_ins))) in
  Alcotest.(check bool) "latest first" false model.show_all;
  let model, _ = Ui_weight_page.update model Toggle_show_all in
  Alcotest.(check bool) "all" true model.show_all

let showing () = fst Ui_weight_page.(update init (Host (result two_weigh_ins)))

let test_page_removes_a_weigh_in () =
  let model = showing () in
  let model, _ = Ui_weight_page.update model Toggle_editing in
  let model, effects = Ui_weight_page.update model (Press_remove "w2") in
  Alcotest.(check int) "confirms first" 1 (List.length effects);
  let model, effects = Ui_weight_page.update model (Press_remove "w2") in
  Alcotest.(check bool)
    "calls" true
    (effects
    = [
        Call_tool
          ( Remove_weigh_in "w2",
            "delete_weight",
            `Assoc [ ("id", `String "w2") ] );
      ]);
  Alcotest.(check bool) "busy" true (Ui_weight_page.busy model);
  let _, effects = Ui_weight_page.update model (Press_remove "w1") in
  Alcotest.(check int) "one removal at a time" 0 (List.length effects);
  let model, effects =
    Ui_weight_page.update model
      (Host (Call_finished (Remove_weigh_in "w2", parse {|{"deleted": true}|})))
  in
  Alcotest.(check bool)
    "tells the model" true
    (effects = [ Tell_model "The user deleted weigh-in w2 (81.5 kg)." ]);
  Alcotest.(check (list string)) "w1 alone" [ "w1" ] (shown model);
  Alcotest.(check bool) "idle again" false (Ui_weight_page.busy model)

let test_page_failed_removal () =
  let model = showing () in
  let model, _ = Ui_weight_page.update model (Press_remove "w1") in
  let model, _ = Ui_weight_page.update model (Press_remove "w1") in
  let model, effects =
    Ui_weight_page.update model
      (Host (Call_failed (Remove_weigh_in "w1", "Weigh-in not found")))
  in
  Alcotest.(check int) "nothing to do" 0 (List.length effects);
  Alcotest.(check bool)
    "failed" true
    (Ui_action.state (Ui_weight_page.removal model "w1")
    = Failed "Weigh-in not found");
  Alcotest.(check (list string)) "kept" [ "w1"; "w2" ] (shown model);
  let model, _ = Ui_weight_page.update model (Press_remove "w1") in
  let _, effects =
    Ui_weight_page.update model
      (Host (Call_finished (Remove_weigh_in "w1", parse {|{"deleted": false}|})))
  in
  Alcotest.(check int) "not told" 0 (List.length effects)

let test_page_failed_result () =
  let model, _ =
    Ui_weight_page.update Ui_weight_page.init
      (Host
         (Tool_result
            { is_error = true; structured_content = None; text = "not found" }))
  in
  Alcotest.(check bool)
    "unavailable" true
    (model.phase = Unavailable "not found")

let () =
  Alcotest.run "ui_weight"
    [
      ( "time",
        [
          Alcotest.test_case "rfc3339" `Quick test_rfc3339;
          Alcotest.test_case "rfc3339 round trips" `Quick rfc3339_round_trips;
        ] );
      ("decode", [ Alcotest.test_case "decode" `Quick test_decode ]);
      ( "view",
        [
          Alcotest.test_case "text" `Quick test_text;
          Alcotest.test_case "chart" `Quick test_chart;
          Alcotest.test_case "trend" `Quick test_trend;
          Alcotest.test_case "visible rows" `Quick test_visible_rows;
          Alcotest.test_case "ticks" `Quick test_ticks;
          Alcotest.test_case "chart line" `Quick test_chart_line;
          Alcotest.test_case "weigh-ins stay inside the plot" `Quick
            weigh_ins_stay_inside_the_plot;
        ] );
      ( "page",
        [
          Alcotest.test_case "shows a list" `Quick test_page_shows_a_list;
          Alcotest.test_case "shows all" `Quick test_page_shows_all;
          Alcotest.test_case "removes a weigh-in" `Quick
            test_page_removes_a_weigh_in;
          Alcotest.test_case "failed removal" `Quick test_page_failed_removal;
          Alcotest.test_case "failed result" `Quick test_page_failed_result;
        ] );
    ]

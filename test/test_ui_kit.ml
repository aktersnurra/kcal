let html view = Vdom.to_html view

let contains text ~fragment =
  let length = String.length fragment in
  let rec go from =
    from + length <= String.length text
    && (String.equal (String.sub text from length) fragment || go (from + 1))
  in
  go 0

let check_contains name view fragment =
  let html = html view in
  if not (contains html ~fragment) then
    Alcotest.failf "%s: %S not in %s" name fragment html

let check_lacks name view fragment =
  let html = html view in
  if contains html ~fragment then
    Alcotest.failf "%s: %S in %s" name fragment html

let test_row () =
  let row =
    Ui_kit.row ~mark:"Just logged" ~tag:"Withings" ~figure:"80.9"
      ~label:"Tue 8 Dec" ()
  in
  check_contains "figure first" row {|class="row-figure">80.9|};
  check_contains "label" row ">Tue 8 Dec<";
  check_contains "tag" row {|class="row-tag">Withings<|};
  check_contains "mark" row {|title="Just logged"|};
  let plain = Ui_kit.row ~figure:"62 / 140 g" ~label:"Protein" () in
  check_lacks "no tag" plain "row-tag";
  check_lacks "no mark" plain "row-mark";
  (* A failed call shows under its row and is announced. *)
  let failed, _ = Ui_action.press Destructive Ui_action.idle in
  let failed, _ = Ui_action.press Destructive failed in
  let failed = Ui_action.failed "Meal not found" failed in
  let with_failure =
    Ui_kit.row
      ~below:(Ui_kit.action_failure failed)
      ~figure:"300 kcal" ~label:"Oats" ()
  in
  check_contains "failure shown" with_failure "Meal not found";
  check_contains "failure announced" with_failure {|role="alert"|}

let meter value = Ui_kit.meter ~label:"Calories" ~value ~target:2000. ()

let test_meter_marks_over_target () =
  let under = meter 900. in
  check_lacks "under" under "is-over";
  check_contains "fill" under "--fill:0.4500";
  check_contains "a meter" under {|role="meter"|};
  (* Over, like a day in Trends: the bar is what was eaten, blue up to the
     target and red past it, with no track left over. *)
  let over = meter 2200. in
  check_contains "over" over "is-over";
  check_contains "target where it falls" over "--target:0.9091";
  check_contains "full" over "--fill:1.0000";
  check_lacks "no tick" over "meter-tick";
  let far = meter 4000. in
  check_contains "target halfway" far "--target:0.5000"

let test_hero () =
  let left = Ui_kit.hero ~figure:"1\u{202f}100" ~unit_:"kcal left" () in
  check_contains "figure" left "1\u{202f}100";
  check_contains "unit" left ">kcal left<";
  check_lacks "no flag" left "hero-flag";
  let over = Ui_kit.hero ~flag:"over" ~figure:"180" ~unit_:"kcal" () in
  check_contains "flag" over {|class="hero-flag">over<|};
  check_contains "the figure turns red" over {|class="hero-figure is-over"|};
  check_lacks "only over" left "is-over";
  let toward =
    Ui_kit.hero ~aside:"\u{2212}1.8 kg" ~aside_tone:Good ~figure:"81.2"
      ~unit_:"kg" ()
  in
  check_contains "good aside" toward {|class="hero-aside is-good"|};
  check_lacks "plain aside" left "is-good"

let test_text_button_icon () =
  let edit = Ui_kit.text_button ~icon:Pencil ~label:"Edit" () in
  check_contains "label" edit ">Edit<";
  check_contains "icon" edit "<svg";
  check_lacks "plain" (Ui_kit.text_button ~label:"Retry" ()) "<svg"

let test_remove_button () =
  let remove control =
    Ui_kit.remove_button ~label:"Remove" ~subject:"Banana" control ()
  in
  let idle = remove Ui_action.idle in
  check_contains "named for its row" idle {|aria-label="Remove Banana"|};
  check_lacks "an icon, not a word" idle ">Remove<";
  let confirming, _ = Ui_action.press Destructive Ui_action.idle in
  (* Asking turns the bin into a red pill that says what the next press does. *)
  check_contains "asks" (remove confirming) ">Remove<";
  check_contains "announced as asking" (remove confirming)
    {|aria-label="Confirm: Remove Banana"|};
  check_lacks "no question mark" (remove confirming) "?";
  check_contains "keeps the bin" (remove confirming) "<svg";
  let pending, _ = Ui_action.press Destructive confirming in
  check_contains "spins" (remove pending) "spinner";
  check_contains "held" (remove pending) {|disabled="true"|}

let () =
  Alcotest.run "ui_kit"
    [
      ( "kit",
        [
          Alcotest.test_case "row" `Quick test_row;
          Alcotest.test_case "meter marks over target" `Quick
            test_meter_marks_over_target;
          Alcotest.test_case "hero" `Quick test_hero;
          Alcotest.test_case "remove button" `Quick test_remove_button;
          Alcotest.test_case "text button icon" `Quick test_text_button_icon;
        ] );
    ]

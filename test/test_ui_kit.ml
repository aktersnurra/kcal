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

let button control =
  Ui_kit.action_button ~kind:Destructive ~label:"Delete"
    ~confirm_label:"Confirm delete" control ()

let test_button_follows_its_state () =
  let idle = Ui_action.idle in
  check_contains "idle label" (button idle) "Delete";
  check_contains "idle enabled" (button idle) {|disabled="false"|};
  let confirming, _ = Ui_action.press Destructive idle in
  check_contains "confirm label" (button confirming) "Confirm delete";
  check_contains "confirm class" (button confirming) "is-confirming";
  let pending, _ = Ui_action.press Destructive confirming in
  check_contains "pending spinner" (button pending) "spinner";
  check_contains "pending busy" (button pending) {|aria-busy="true"|};
  check_contains "pending disabled" (button pending) {|disabled="true"|};
  let failed = Ui_action.failed "Meal not found" pending in
  check_contains "failure shown" (button failed) "Meal not found";
  check_contains "failure announced" (button failed) {|role="alert"|};
  check_contains "retry label" (button failed) ">Delete<"

let test_meter_marks_over_target () =
  let under =
    Ui_kit.meter ~label:"Calories" ~value:900. ~target:2200. ~text:"900 / 2200"
  in
  check_lacks "under" under "is-over";
  check_contains "fill" under "0.4091";
  let over =
    Ui_kit.meter ~label:"Calories" ~value:2500. ~target:2200.
      ~text:"2500 / 2200"
  in
  check_contains "over" over "is-over";
  check_contains "fill capped" over "1.0000"

let () =
  Alcotest.run "ui_kit"
    [
      ( "kit",
        [
          Alcotest.test_case "button follows its state" `Quick
            test_button_follows_its_state;
          Alcotest.test_case "meter marks over target" `Quick
            test_meter_marks_over_target;
        ] );
    ]

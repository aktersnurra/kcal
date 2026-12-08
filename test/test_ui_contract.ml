(* The pages decode what the server returns: every tool that opens a page,
   called through the real dispatch, decodes with the page's model. *)

let both_scopes user = Auth.{ user; scopes = [ "ledger:read"; "ledger:write" ] }

(* What a page receives: the host parses JSON into JavaScript values and the
   bridge serializes them again, so an integral float arrives as an integer. *)
let rec through_javascript = function
  | `Float value when Float.is_integer value -> `Int (Float.to_int value)
  | `Assoc fields ->
      `Assoc
        (List.map
           (fun (name, value) -> (name, through_javascript value))
           fields)
  | `List values -> `List (List.map through_javascript values)
  | json -> json

let structured_content name = function
  | Ok (`Assoc fields) -> (
      match List.assoc_opt "result" fields with
      | Some (`Assoc result) -> (
          match
            ( List.assoc_opt "isError" result,
              List.assoc_opt "structuredContent" result )
          with
          | (None | Some (`Bool false)), Some content ->
              through_javascript content
          | _ ->
              Alcotest.fail
                (name ^ ": tool failed: "
                ^ Yojson.Safe.to_string (`Assoc result)))
      | _ -> Alcotest.fail (name ^ ": no result"))
  | _ -> Alcotest.fail (name ^ ": no response")

let decodes name decode content =
  match decode content with
  | Ok value -> value
  | Error error -> Alcotest.fail (name ^ ": " ^ Ui_decode.error_to_string error)

let string_field name = function
  | `Assoc fields -> (
      match List.assoc_opt name fields with
      | Some (`String value) -> value
      | _ -> Alcotest.fail ("no string " ^ name))
  | _ -> Alcotest.fail "not an object"

let test_opening_tools_decode () =
  Test_support.with_store (fun store user ->
      let service = Service.make ~store in
      let handle name arguments =
        Mcp.handle ~service ~identity:(both_scopes user)
          (`Assoc
             [
               ("jsonrpc", `String "2.0");
               ("id", `Int 1);
               ("method", `String "tools/call");
               ( "params",
                 `Assoc
                   [ ("name", `String name); ("arguments", `Assoc arguments) ]
               );
             ])
      in
      let call name arguments =
        structured_content name (handle name arguments)
      in
      let range =
        [
          ("from_date", `String "2025-11-30"); ("to_date", `String "2025-12-06");
        ]
      in
      (* Nothing recorded: every optional part is null. *)
      ignore
        (decodes "empty get_context" Ui_today.decode (call "get_context" []));
      ignore
        (decodes "empty get_daily_series" Ui_trends.decode
           (call "get_daily_series" range));
      (match
         decodes "empty query_weights" Ui_weight.decode
           (call "query_weights" [])
       with
      | { weights = []; target_kg = None } -> ()
      | _ -> Alcotest.fail "expected no weigh-ins");
      ignore
        (call "set_goals"
           [
             ("timezone", `String "+01:00");
             ("weekday_calorie_target_kcal", `Int 2000);
             ("weekend_calorie_target_kcal", `Int 2200);
             ("protein_target_g", `Int 140);
             ("eating_window_start", `String "00:00");
             ("eating_window_end", `String "23:59");
             ("target_weight_kg", `Float 78.5);
           ]);
      let item description kcal protein =
        `Assoc
          [
            ("description", `String description);
            ("calories_kcal", `Int kcal);
            ("protein_g", `Float protein);
            ("fat_g", `Float 3.5);
            ("confidence", `Float 0.8);
          ]
      in
      let recorded =
        call "record_meal"
          [
            ("label", `String "breakfast");
            ("items", `List [ item "oats" 300 10.4; item "oat milk" 150 1.5 ]);
          ]
      in
      let meal_id = string_field "id" recorded in
      let first_item_id =
        match decodes "record_meal" Ui_meal.decode recorded with
        | Ui_meal.Meal { items = [ first; _ ]; _ } -> first.id
        | _ -> Alcotest.fail "record_meal: expected two items"
      in
      let meal name arguments =
        match decodes name Ui_meal.decode (call name arguments) with
        | Ui_meal.Meal meal -> meal
        | Ui_meal.Deleted -> Alcotest.fail (name ^ ": expected a meal")
      in
      ignore
        (meal "update_meal"
           [ ("id", `String meal_id); ("label", `String "brunch") ]);
      ignore
        (meal "add_meal_item"
           [ ("meal_id", `String meal_id); ("item", item "banana" 105 1.3) ]);
      ignore
        (meal "update_meal_item"
           [
             ("id", `String first_item_id);
             ("calories_kcal", `Int 350);
             ("reason", `String "bigger bowl");
           ]);
      (match (meal "get_meal" [ ("id", `String meal_id) ]).items with
      | first :: _ ->
          Alcotest.(check (list (option string)))
            "revision reasons" [ Some "bigger bowl" ]
            (List.map (fun (r : Ui_meal.revision) -> r.reason) first.revisions)
      | [] -> Alcotest.fail "get_meal: no items");
      ignore (meal "delete_meal_item" [ ("id", `String first_item_id) ]);
      ignore (call "record_weight" [ ("weight_kg", `Float 81.2) ]);
      ignore (call "record_weight" [ ("weight_kg", `Int 81) ]);
      (match
         decodes "query_weights" Ui_weight.decode (call "query_weights" [])
       with
      | { weights = [ _; _ ]; target_kg = Some 78.5 } -> ()
      | _ -> Alcotest.fail "expected two weigh-ins");
      let context =
        decodes "get_context" Ui_today.decode (call "get_context" [])
      in
      Alcotest.(check (option (float 0.)))
        "protein target" (Some 140.) context.protein_target_g;
      Alcotest.(check bool)
        "eating window" true
        (Option.is_some context.eating_window);
      ignore
        (decodes "get_daily_series" Ui_trends.decode
           (call "get_daily_series" range));
      (match
         decodes "delete_meal" Ui_meal.decode
           (call "delete_meal" [ ("id", `String meal_id) ])
       with
      | Ui_meal.Deleted -> ()
      | Ui_meal.Meal _ -> Alcotest.fail "delete_meal: expected deleted");
      (* The meal card's refresh tells a deleted meal by get_meal's error. *)
      match handle "get_meal" [ ("id", `String meal_id) ] with
      | Ok (`Assoc fields) -> (
          match List.assoc_opt "result" fields with
          | Some result ->
              Alcotest.(check bool)
                "missing meal" true
                (match Ui_protocol.tool_result result with
                | Ok { is_error = true; text; _ } ->
                    String.equal text Ui_meal_page.missing_meal
                | _ -> false)
          | None -> Alcotest.fail "get_meal: no result")
      | _ -> Alcotest.fail "get_meal: no response")

let () =
  Alcotest.run "ui_contract"
    [
      ( "contract",
        [
          Alcotest.test_case "opening tools decode" `Quick
            test_opening_tools_decode;
        ] );
    ]

let budget_bytes = 300_000

let pages =
  [
    ("today", Ui_pages.today);
    ("trends", Ui_pages.trends);
    ("meal", Ui_pages.meal);
    ("weight", Ui_pages.weight);
  ]

let count_occurrences ~needle haystack =
  let needle = String.lowercase_ascii needle
  and haystack = String.lowercase_ascii haystack in
  let needle_length = String.length needle in
  let rec count from total =
    if from + needle_length > String.length haystack then total
    else if String.equal (String.sub haystack from needle_length) needle then
      count (from + needle_length) (total + 1)
    else count (from + 1) total
  in
  count 0 0

let starts_with ~prefix value =
  String.length value >= String.length prefix
  && String.equal (String.sub value 0 (String.length prefix)) prefix

let test_document (name, html) () =
  Alcotest.(check bool)
    (name ^ " is an HTML document")
    true
    (starts_with ~prefix:"<!DOCTYPE html>" html);
  Alcotest.(check int)
    (name ^ " has one inline script")
    1
    (count_occurrences ~needle:"<script>" html);
  Alcotest.(check int)
    (name ^ " closes its script only once")
    1
    (count_occurrences ~needle:"</script" html)

let test_budget (name, html) () =
  Stdlib.Printf.printf "%s: %d bytes\n" name (String.length html);
  Alcotest.(check bool)
    (Stdlib.Printf.sprintf "%s is at most %d bytes (is %d)" name budget_bytes
       (String.length html))
    true
    (String.length html <= budget_bytes)

let contains ~needle haystack = count_occurrences ~needle haystack > 0

let test_escaping () =
  let html = Embed_pages_fixture.hostile in
  test_document ("hostile", html) ();
  Alcotest.(check bool)
    "a closing script tag in the script is escaped" true
    (contains ~needle:{|<\/SCRIPT>|} html);
  Alcotest.(check bool)
    "a comment opener in the script is escaped" true
    (contains ~needle:{|<\!-- not a comment|} html)

let () =
  Alcotest.run "ui_pages"
    [
      ("escaping", [ Alcotest.test_case "hostile script" `Quick test_escaping ]);
      ( "document",
        List.map
          (fun ((name, _) as page) ->
            Alcotest.test_case name `Quick (test_document page))
          pages );
      ( "budget",
        List.map
          (fun ((name, _) as page) ->
            Alcotest.test_case name `Quick (test_budget page))
          pages );
    ]

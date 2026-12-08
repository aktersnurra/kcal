open Vdom

let action_failure control =
  match Ui_action.state control with
  | Failed message ->
      [
        elt "p"
          ~a:[ class_ "action-error"; attr "role" "alert" ]
          [ text message ];
      ]
  | _ -> []

(* Line icons on a 16 grid, drawn in the text colour. *)
let line_icon d =
  svg_elt "svg"
    ~a:
      [
        attr "viewBox" "0 0 16 16";
        attr "width" "16";
        attr "height" "16";
        attr "aria-hidden" "true";
        class_ "icon";
      ]
    [
      svg_elt "path"
        ~a:
          [
            attr "d" d;
            attr "fill" "none";
            attr "stroke" "currentColor";
            attr "stroke-width" "1.2";
            attr "stroke-linecap" "round";
            attr "stroke-linejoin" "round";
          ]
        [];
    ]

let trash_icon =
  line_icon
    "M2.5 4h11M6 4V2.5h4V4M4 4l.7 9.5h6.6L12 4M6.75 6.5v4.5M9.25 6.5v4.5"

type icon = Chevron_down | Pencil | Check

let icon = function
  | Chevron_down -> line_icon "M4 6.5l4 4 4-4"
  | Pencil -> line_icon "M10.5 2.5l3 3-8 8H2.5v-3zM9 4l3 3"
  | Check -> line_icon "M3 8.5l3.25 3.25L13 5"

(* A quiet bin in its own column; asked once more in red before it calls. *)
let remove_button ?(disabled = false) ~label ~subject control msg =
  let state = Ui_action.state control in
  let cls, content, busy =
    match state with
    | Idle | Failed _ -> ("button button-icon", [ trash_icon ], false)
    | Confirming _ ->
        ("button button-icon is-confirming", [ trash_icon; text label ], false)
    | Pending ->
        ( "button button-icon is-pending",
          [ elt "span" ~a:[ class_ "spinner"; attr "aria-hidden" "true" ] [] ],
          true )
  in
  div
    ~a:[ class_ "row-action" ]
    [
      elt "button"
        ~a:
          [
            type_button;
            class_ cls;
            attr "aria-label"
              (match state with
              | Confirming _ -> "Confirm: " ^ label ^ " " ^ subject
              | _ -> label ^ " " ^ subject);
            Vdom.disabled (busy || disabled);
            attr "aria-busy" (if busy then "true" else "false");
            onclick (fun _ -> msg);
          ]
        content;
    ]

let text_button ?(primary = false) ?icon:shape ~label msg =
  elt "button"
    ~a:
      [
        type_button;
        class_ (if primary then "button button-ink" else "button button-ghost");
        onclick (fun _ -> msg);
      ]
    (List.map icon (Option.to_list shape) @ [ text label ])

let actions buttons = div ~a:[ class_ "actions" ] buttons
let eyebrow content = elt "p" ~a:[ class_ "eyebrow" ] [ text content ]

type tone = Good | Bad

let hero ?flag ?aside ?aside_tone ~figure ~unit_ () =
  elt "p"
    ~a:[ class_ "hero" ]
    ([
       elt "span"
         ~a:
           [
             class_
               (if Option.is_some flag then "hero-figure is-over"
                else "hero-figure");
           ]
         [ text figure ];
       elt "span" ~a:[ class_ "hero-unit" ] [ text unit_ ];
     ]
    @ List.map
        (fun flag -> elt "span" ~a:[ class_ "hero-flag" ] [ text flag ])
        (Option.to_list flag)
    @ List.map
        (fun aside ->
          elt "span"
            ~a:
              [
                class_
                  (match aside_tone with
                  | Some Good -> "hero-aside is-good"
                  | Some Bad -> "hero-aside is-bad"
                  | None -> "hero-aside");
              ]
            [ text aside ])
        (Option.to_list aside))

let share value = Printf.sprintf "%.4f" value

(* Drawn like a day in Trends: under target the track is the target and the
   fill what was eaten; over it the bar is what was eaten, blue up to the
   target and red past it. *)
let meter ~label ~value ~target () =
  let ratio = if target <= 0. then 0. else Float.max 0. (value /. target) in
  let over = ratio > 1. in
  let target_at, fill = if over then (1. /. ratio, 1.) else (1., ratio) in
  div
    ~a:
      [
        class_ (if over then "meter is-over" else "meter");
        style "--fill" (share fill);
        style "--target" (share target_at);
      ]
    [
      div
        ~a:
          [
            class_ "meter-track";
            attr "role" "meter";
            attr "aria-label" label;
            attr "aria-valuemin" "0";
            attr "aria-valuemax" (Printf.sprintf "%g" target);
            attr "aria-valuenow" (Printf.sprintf "%g" value);
          ]
        ([ elt "span" ~a:[ class_ "meter-fill" ] [] ]
        @ if over then [ elt "span" ~a:[ class_ "meter-over" ] [] ] else []);
    ]

(* Every row reads the same way: its number first, what it is in grey on the
   right, and an action at the end. *)
let row ?mark ?tag ?action ?(below = []) ~figure ~label () =
  elt "li"
    ~a:[ class_ "row" ]
    (div
       ~a:[ class_ "row-main" ]
       ([
          elt "span"
            ~a:[ class_ "row-figure" ]
            (text figure
            :: List.map
                 (fun title ->
                   elt "span" ~a:[ class_ "row-mark"; attr "title" title ] [])
                 (Option.to_list mark));
          elt "span"
            ~a:[ class_ "row-label" ]
            (List.map
               (fun tag -> elt "span" ~a:[ class_ "row-tag" ] [ text tag ])
               (Option.to_list tag)
            @ [ text label ]);
        ]
       @ Option.to_list action)
    :: below)

let rows items = elt "ul" ~a:[ class_ "rows" ] items

(* SVG elements take attributes: their className property is read-only. *)
let svg name attributes children =
  svg_elt name
    ~a:(List.map (fun (key, value) -> attr key value) attributes)
    children

let svg_path cls d = svg "path" [ ("class", cls); ("d", d) ] []

let plot ~label ~height shapes =
  svg "svg"
    [
      ("viewBox", Printf.sprintf "0 0 %g %g" Ui_chart.plot_width height);
      ("preserveAspectRatio", "none");
      ("role", "img");
      ("aria-label", label);
      ("style", Printf.sprintf "height: %gpx" height);
    ]
    shapes

let gridlines heights =
  svg_path "grid"
    (String.concat ""
       (List.map
          (fun y -> Printf.sprintf "M0 %gH%g" y Ui_chart.plot_width)
          heights))

(* Values beside the plot, each level with its line. *)
let scale ~height labels =
  div
    ~a:[ class_ "chart-scale"; style "height" (Printf.sprintf "%gpx" height) ]
    (List.map
       (fun (label, y) ->
         elt "span"
           ~a:[ style "top" (Printf.sprintf "%.2f%%" (y /. height *. 100.)) ]
           [ text label ])
       labels)

let chart_row ~height ~labels svg =
  div ~a:[ class_ "chart-row" ] [ svg; scale ~height labels ]

(* Labels centred under positions across the plot. *)
let axis labels =
  div
    ~a:[ class_ "chart-row" ]
    [
      div
        ~a:[ class_ "chart-axis" ]
        (List.map
           (fun (x, label, strong) ->
             elt "span"
               ~a:
                 [
                   class_ (if strong then "" else "is-empty");
                   style "left"
                     (Printf.sprintf "%.2f%%"
                        (x /. Ui_chart.plot_width *. 100.));
                 ]
               [ text label ])
           labels);
      div [];
    ]

let weight_plot ?(scale = true) ?mark ~label (chart : Ui_chart.weight_chart) =
  chart_row ~height:chart.height
    ~labels:
      (if scale then List.map (fun (kg, y) -> (string_of_int kg, y)) chart.ticks
       else [])
    (plot ~label ~height:chart.height
       ((if scale then [ gridlines (List.map snd chart.ticks) ] else [])
       @ [
           svg "defs" []
             [
               svg "linearGradient"
                 [
                   ("id", "weight-shade");
                   ("x1", "0");
                   ("y1", "0");
                   ("x2", "0");
                   ("y2", "1");
                 ]
                 [
                   svg "stop" [ ("class", "shade-top"); ("offset", "0") ] [];
                   svg "stop" [ ("class", "shade-bottom"); ("offset", "1") ] [];
                 ];
             ];
           svg_path "weight-shade"
             (Ui_chart.area_path ~bottom:chart.height chart.line);
           (* A line through the readings marks them already. *)
           svg_path "weight-dots"
             (if chart.line = chart.dots then ""
              else Ui_chart.dot_path chart.dots);
           svg_path "weight-line" (Ui_chart.line_path chart.line);
         ]
       @ (List.map
            (fun point ->
              [
                svg_path "weight-mark-ring" (Ui_chart.dot_path [ point ]);
                svg_path "weight-mark" (Ui_chart.dot_path [ point ]);
              ])
            (Option.to_list mark)
         |> List.concat)))

let skeleton () =
  div
    ~a:
      [
        class_ "skeleton"; attr "aria-busy" "true"; attr "aria-label" "Loading";
      ]
    [
      elt "span" ~a:[ class_ "skeleton-line is-short" ] [];
      elt "span" ~a:[ class_ "skeleton-line is-hero" ] [];
      elt "span" ~a:[ class_ "skeleton-line" ] [];
      elt "span" ~a:[ class_ "skeleton-line is-bar" ] [];
    ]

let notice ~title ~body =
  div
    ~a:[ class_ "notice" ]
    [
      elt "p" ~a:[ class_ "notice-title" ] [ text title ];
      elt "p" ~a:[ class_ "notice-body" ] [ text body ];
    ]

let failure ?retry ~title ~body () =
  div
    ~a:[ class_ "notice is-failure"; attr "role" "alert" ]
    ([
       elt "p" ~a:[ class_ "notice-title" ] [ text title ];
       elt "p" ~a:[ class_ "notice-body" ] [ text body ];
     ]
    @ List.map
        (fun msg -> actions [ text_button ~label:"Retry" msg ])
        (Option.to_list retry))

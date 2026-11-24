(* Trends: how intake and weight went over a range, from get_daily_series, or
   the weigh-ins themselves, from query_weights. Behaviour lives in
   Ui_trends_page; this file renders it and performs its effects. *)

open Vdom
module Page = Ui_trends_page
module View = Ui_trends_view
module Host_context = Ui_protocol.Host_context

type model = { page : Page.model; context : Host_context.t }
type msg = Page of Page.msg

let local_time context seconds =
  Ui_bridge.local_time ?time_zone:context.Host_context.time_zone
    ?locale:context.locale seconds

let line ?(cls = "line") content = elt "p" ~a:[ class_ cls ] [ text content ]
let number value = Printf.sprintf "%g" value

(* SVG elements take attributes: their className property is read-only. *)
let svg name attributes children =
  svg_elt name
    ~a:(List.map (fun (key, value) -> attr key value) attributes)
    children

let path cls d = svg "path" [ ("class", cls); ("d", d) ] []

(* A plot with its scale on the right and the range's ends below. *)
let frame ~title ?key ~label ~height ~top ~bottom ~first ~last shapes =
  div
    ~a:[ class_ "chart" ]
    [
      div
        ~a:[ class_ "chart-head" ]
        (elt "h2" ~a:[ class_ "section-title" ] [ text title ]
        :: Option.to_list key);
      div
        ~a:[ class_ "chart-plot" ]
        [
          svg "svg"
            [
              ("viewBox", Printf.sprintf "0 0 %g %g" View.plot_width height);
              ("preserveAspectRatio", "none");
              ("role", "img");
              ("aria-label", label);
              ("style", Printf.sprintf "height: %gpx" height);
            ]
            (path "grid"
               (Printf.sprintf "M0 0H%gM0 %gH%g" View.plot_width height
                  View.plot_width)
            :: shapes);
          div
            ~a:[ class_ "chart-scale" ]
            [ elt "span" [ text top ]; elt "span" [ text bottom ] ];
        ];
      div
        ~a:[ class_ "chart-axis" ]
        [ elt "span" [ text first ]; elt "span" [ text last ] ];
    ]

let calorie_chart ~label ~first ~last (chart : View.calorie_chart) =
  let bars =
    List.map
      (fun (bar : View.bar) ->
        svg "rect"
          [
            ("class", if bar.over_target then "bar is-over" else "bar");
            ("x", number bar.x);
            ("y", number bar.y);
            ("width", number bar.width);
            ("height", number bar.height);
          ]
          [])
      chart.bars
  and targets =
    String.concat ""
      (List.map
         (fun (tick : View.tick) ->
           Printf.sprintf "M%g %gH%g" tick.x1 tick.y tick.x2)
         chart.targets)
  in
  let key =
    if chart.targets = [] then None
    else
      Some
        (elt "span"
           ~a:[ class_ "chart-key" ]
           [
             elt "span" ~a:[ class_ "key-target"; attr "aria-hidden" "true" ] [];
             text "target";
           ])
  in
  frame ~title:"Calories, kcal" ?key ~label ~height:chart.height
    ~top:(string_of_int chart.top_kcal)
    ~bottom:"0" ~first ~last
    (bars @ [ path "target" targets ])

let weight_chart ~label ~first ~last (chart : View.weight_chart) =
  frame ~title:"Weight, kg" ~label ~height:chart.height
    ~top:(Printf.sprintf "%.1f" chart.high_kg)
    ~bottom:(Printf.sprintf "%.1f" chart.low_kg)
    ~first ~last
    [
      path "weight-line" (View.line_path chart.points);
      path "weight-dots" (View.dot_path chart.points);
    ]

let head ?action ~eyebrow ~headline ~subline () =
  elt "header"
    ~a:[ class_ "page-head" ]
    (div
       [
         line ~cls:"eyebrow" eyebrow;
         elt "p" ~a:[ class_ "headline" ] [ text headline ];
         line ~cls:"subline" subline;
       ]
    :: Option.to_list action)

let days_view ~from_date ~to_date days =
  let range = View.range_label ~from_date ~to_date in
  let first = View.date_label from_date and last = View.date_label to_date in
  let section content = elt "section" ~a:[ class_ "section" ] [ content ] in
  let sections =
    match (View.calorie_chart days, View.day_weight_chart days) with
    | None, None -> [ section (line "No meals or weigh-ins in this range.") ]
    | calories, weight ->
        [
          section
            (match calories with
            | Some chart ->
                calorie_chart
                  ~label:("Calories per day, " ^ range)
                  ~first ~last chart
            | None -> line "No meals logged in this range.");
          section
            (match weight with
            | Some chart ->
                weight_chart
                  ~label:("Daily mean weight, " ^ range)
                  ~first ~last chart
            | None -> line "No weigh-ins in this range.");
        ]
  in
  div
    ~a:[ class_ "trends" ]
    (head ~eyebrow:range ~headline:(View.days_headline days)
       ~subline:(View.days_subline days) ()
    :: sections)

let weigh_in_row model index (weigh_in : Ui_trends.weigh_in) =
  let page = model.page in
  let removal = Page.removal page weigh_in.id in
  elt "li"
    ~a:[ class_ "row"; style "--i" (string_of_int (min index 6)) ]
    ([
       div
         ~a:[ class_ "row-main" ]
         ([
            elt "span"
              ~a:[ class_ "row-title" ]
              [ text (local_time model.context weigh_in.measured_at) ];
            elt "span"
              ~a:[ class_ "row-value" ]
              [ text (Ui_format.kg weigh_in.weight_kg) ];
          ]
         @
         if page.editing then
           [
             Ui_kit.action_button
               ~disabled:(Page.busy page && Ui_action.state removal <> Pending)
               ~show_failure:false ~kind:Destructive ~label:"Remove"
               ~confirm_label:"Confirm" removal
               (Page (Press_remove weigh_in.id));
           ]
         else []);
       line ~cls:"row-detail" (View.source_label weigh_in.source);
     ]
    @ Ui_kit.action_failure removal)

let weights_view model weights =
  match weights with
  | [] ->
      Ui_kit.notice ~title:"No weigh-ins in this range"
        ~body:"Weights logged in the chat or from Withings show up here."
  | (first : Ui_trends.weigh_in) :: _ ->
      let last = List.hd (List.rev weights) in
      let date seconds = local_time model.context seconds in
      div
        ~a:[ class_ "trends" ]
        [
          head ~eyebrow:"Weigh-ins"
            ~headline:(View.weights_headline weights)
            ~subline:(View.weights_subline weights)
            ~action:
              (Ui_kit.text_button
                 ~label:(if model.page.editing then "Done" else "Edit")
                 (Page Toggle_editing))
            ();
          (match View.weigh_in_chart weights with
          | Some chart when List.length weights > 1 ->
              elt "section"
                ~a:[ class_ "section" ]
                [
                  weight_chart ~label:"Weigh-ins over time"
                    ~first:(date first.measured_at)
                    ~last:(date last.measured_at) chart;
                ]
          | _ -> text "");
          elt "ul"
            ~a:[ class_ "rows" ]
            (List.mapi (weigh_in_row model) (List.rev weights));
        ]

let view model =
  match model.page.phase with
  | Waiting ->
      Ui_kit.notice ~title:"Reading trends" ~body:"Waiting for the range."
  | Unavailable reason ->
      Ui_kit.failure ~title:"Couldn't load trends"
        ~body:(Ui_format.sentence reason ^ " Nothing was changed.")
  | Showing (Days { from_date; to_date; days; _ }) ->
      days_view ~from_date ~to_date days
  | Showing (Weights weights) -> weights_view model weights

let () =
  let app = ref None and bridge = ref None in
  let send msg = Option.iter (fun app -> Vdom_blit.process app msg) !app in
  let perform = function
    | Page.Call_tool (tag, name, arguments) ->
        Option.iter
          (fun bridge -> Ui_bridge.call_tool bridge tag ~name ~arguments)
          !bridge
    | Tell_model text ->
        Option.iter
          (fun bridge -> Ui_bridge.update_model_context bridge ~text)
          !bridge
    | After (milliseconds, msg) ->
        Ui_bridge.after ~milliseconds (fun () -> send (Page msg))
  in
  let update model (Page msg) =
    let context =
      match msg with
      | Host (Ready context | Context_changed context) -> context
      | _ -> model.context
    in
    let page, effects = Page.update model.page msg in
    List.iter perform effects;
    { page; context }
  in
  let running =
    Vdom_blit.run
      (Vdom.simple_app
         ~init:{ page = Page.init; context = Host_context.empty }
         ~update ~view ())
  in
  app := Some running;
  Js_browser.Element.append_child
    (Js_browser.Document.body Js_browser.document)
    (Vdom_blit.dom running);
  bridge :=
    Some
      (Ui_bridge.start ~name:"kcal-trends" ~version:"1" ~on_event:(fun event ->
           send (Page (Host event))))

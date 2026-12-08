(* Trends: how intake and weight went over a range, from get_daily_series.
   Behaviour lives in Ui_trends_page; this file renders it. *)

open Vdom
module Page = Ui_trends_page
module View = Ui_trends_view

type model = Page.model
type msg = Page of Page.msg

let calorie_plot ~label (chart : View.calorie_chart) =
  let bottom = chart.height in
  let shapes =
    List.concat_map
      (fun (bar : View.bar) ->
        let rounded cls ~top ~bottom =
          Ui_kit.svg_path cls
            (Ui_chart.bar_path ~x:bar.x ~width:bar.width ~top ~bottom)
        in
        let track =
          match bar.track_top with
          | Some top ->
              (* Nothing logged: fainter, like the day's letter below. *)
              [
                rounded
                  (if bar.fill_top = None then "bar-track is-empty"
                   else "bar-track")
                  ~top ~bottom;
              ]
          | None -> []
        and fill =
          match (bar.fill_top, bar.track_top) with
          | Some top, Some target_y when bar.over_target ->
              (* Full to the target, the rest in the over colour above. *)
              [
                Ui_kit.svg_path "bar"
                  (Printf.sprintf "M%g %gV%gH%gV%gZ" bar.x bottom target_y
                     (bar.x +. bar.width) bottom);
                rounded "bar-over" ~top ~bottom:target_y;
              ]
          (* A level, flat like a liquid's, unless it nearly fills the
             track's rounded top. *)
          | Some top, Some target_y when top -. target_y >= 3. ->
              [
                Ui_kit.svg_path "bar"
                  (Printf.sprintf "M%g %gV%gH%gV%gZ" bar.x bottom top
                     (bar.x +. bar.width) bottom);
              ]
          | Some top, _ -> [ rounded "bar" ~top ~bottom ]
          | None, _ -> []
        in
        track @ fill)
      chart.bars
  in
  Ui_kit.chart_row ~height:chart.height
    ~labels:
      (List.map
         (fun (kcal, y) -> (Ui_format.thousands kcal, y))
         chart.gridlines)
    (Ui_kit.plot ~label ~height:chart.height
       (Ui_kit.gridlines (List.map snd chart.gridlines)
       :: Ui_kit.svg_path "baseline"
            (Printf.sprintf "M0 %gH%g" bottom Ui_chart.plot_width)
       :: shapes))

let days_view ({ from_date; to_date; days; _ } : Ui_trends.t) =
  let range = View.range_label ~from_date ~to_date in
  match View.average_kcal days with
  | None ->
      Ui_kit.notice
        ~title:("Nothing logged, " ^ range)
        ~body:"Meals logged in the chat show up here."
  | Some average ->
      let gap =
        match View.target_gap days with
        | Some { kcal; over } ->
            [
              elt "span"
                ~a:[ class_ "hero-aside" ]
                [
                  text (kcal ^ " kcal ");
                  elt "span"
                    ~a:[ class_ (if over then "is-over" else "") ]
                    [ text (if over then "over target" else "under target") ];
                ];
            ]
        | None -> []
      in
      let calories =
        match View.calorie_chart days with
        | Some chart ->
            [ calorie_plot ~label:("Calories per day, " ^ range) chart ]
        | None -> []
      in
      div
        ~a:[ class_ "trends" ]
        [
          Ui_kit.eyebrow range;
          elt "div"
            ~a:[ class_ "hero" ]
            ([
               elt "span" ~a:[ class_ "hero-figure" ] [ text average ];
               elt "span" ~a:[ class_ "hero-unit" ] [ text "kcal a day" ];
             ]
            @ gap);
          div
            ~a:[ class_ "chart" ]
            (calories @ [ Ui_kit.axis (View.axis_labels days) ]);
        ]

let view (model : model) =
  match model with
  | Waiting -> Ui_kit.skeleton ()
  | Unavailable reason ->
      Ui_kit.failure ~title:"Couldn't load trends"
        ~body:(Ui_format.sentence reason ^ " Nothing was changed.")
        ()
  | Showing trends -> days_view trends

let () =
  let app = ref None in
  let send msg = Option.iter (fun app -> Vdom_blit.process app msg) !app in
  let update model (Page msg) = Page.update model msg in
  let running =
    Vdom_blit.run (Vdom.simple_app ~init:Page.init ~update ~view ())
  in
  app := Some running;
  Js_browser.Element.append_child
    (Js_browser.Document.body Js_browser.document)
    (Vdom_blit.dom running);
  ignore
    (Ui_bridge.start ~tools:[] ~name:"kcal-trends" ~version:"1"
       ~on_event:(fun event -> send (Page (Host event))))

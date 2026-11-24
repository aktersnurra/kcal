(* Today: where the day stands against its targets, the body's trend, and a
   way to log a weight. Behaviour lives in Ui_today_page; this file renders
   it and performs its effects. *)

open Vdom
module Page = Ui_today_page
module Host_context = Ui_protocol.Host_context

type model = { page : Page.model; context : Host_context.t }
type msg = Page of Page.msg

let local_time context seconds =
  Ui_bridge.local_time ?time_zone:context.Host_context.time_zone
    ?locale:context.locale seconds

let line ?(cls = "line") content = elt "p" ~a:[ class_ cls ] [ text content ]

let section title body =
  elt "section"
    ~a:[ class_ "section" ]
    ((match title with
       | Some title -> [ elt "h2" ~a:[ class_ "section-title" ] [ text title ] ]
       | None -> [])
    @ body)

let today_section model (today : Ui_today.t) =
  let intake = today.today in
  let calories =
    match (intake.calorie_target_kcal, intake.calories_kcal) with
    | Some target, eaten ->
        [
          Ui_kit.meter ~label:"Calories"
            ~value:(float_of_int (Option.value eaten ~default:0))
            ~target:(float_of_int target)
            ~text:(Ui_today_view.intake_line intake);
        ]
    | None, _ ->
        [
          line ~cls:"subline" (Ui_today_view.intake_line intake);
          line "No calorie target yet. Set goals in the chat.";
        ]
  in
  let protein =
    match today.protein_target_g with
    | Some target ->
        let eaten = Option.value intake.protein_g ~default:0. in
        [
          Ui_kit.meter ~label:"Protein" ~value:eaten ~target
            ~text:
              (Printf.sprintf "%s of %s" (Ui_format.grams eaten)
                 (Ui_format.grams target));
        ]
    | None -> []
  in
  let window =
    match today.eating_window with
    | Some window ->
        let is_open =
          Ui_today_view.window_is_open ~now:(Page.now model.page today) window
        in
        [
          elt "p"
            ~a:[ class_ (if is_open then "status is-open" else "status") ]
            [
              text
                (Ui_today_view.window_line
                   ~now:(Page.now model.page today)
                   window);
            ];
        ]
    | None -> []
  in
  section None
    ([
       line ~cls:"eyebrow" "Today";
       elt "p" ~a:[ class_ "headline" ] [ text (Ui_today_view.headline intake) ];
     ]
    @ [ div ~a:[ class_ "meters" ] (calories @ protein) ]
    @ window)

let weight_form (page : Page.model) =
  let pending = Ui_action.state page.recording = Pending in
  (* Not a <form>: a sandboxed frame without allow-forms never fires submit,
     so Enter is handled on the field itself. *)
  div
    ~a:[ class_ "weight-form" ]
    [
      div
        ~a:[ class_ "field-row" ]
        [
          elt "label"
            ~a:[ class_ "field" ]
            [
              elt "input"
                ~a:
                  [
                    attr "inputmode" "decimal";
                    attr "autocomplete" "off";
                    attr "aria-label" "Weight in kilograms";
                    attr "aria-invalid"
                      (if Option.is_some page.input_error then "true"
                       else "false");
                    value page.weight_input;
                    Vdom.disabled pending;
                    oninput (fun text -> Page (Weight_input text));
                    onkeydown_cancel (fun key ->
                        if key.which = 13 then Some (Page Submit_weight)
                        else None);
                  ]
                [];
              elt "span" ~a:[ class_ "field-suffix" ] [ text "kg" ];
            ];
          Ui_kit.action_button ~show_failure:false ~kind:Safe
            ~label:"Log weight" ~confirm_label:"Log weight" page.recording
            (Page Submit_weight);
        ];
      div
        ((match page.input_error with
           | Some message ->
               [
                 elt "p"
                   ~a:[ class_ "action-error"; attr "role" "alert" ]
                   [ text message ];
               ]
           | None -> [])
        @ Ui_kit.action_failure page.recording);
    ]

let weight_section model (today : Ui_today.t) =
  let page = model.page in
  let latest =
    match (page.logged, today.latest_weight) with
    | Some logged, _ ->
        [
          Ui_kit.stat
            ~value:(Ui_format.kg logged.weight_kg)
            ~detail:
              ("Logged just now \u{00b7} "
              ^ local_time model.context logged.measured_at)
            ();
        ]
    | None, Some weight ->
        [
          Ui_kit.stat
            ~value:(Ui_format.kg weight.weight_kg)
            ~detail:(local_time model.context weight.measured_at)
            ();
        ]
    | None, None -> [ line "No weigh-ins yet." ]
  in
  let trend =
    List.filter_map Fun.id
      [
        Option.map
          (fun trend -> line (Ui_today_view.trend_line trend))
          today.weight_trend;
        Option.map
          (fun target -> line (Ui_today_view.target_line target))
          today.target_weight;
        (if Option.is_some page.logged then
           Some (line "The trend updates the next time the day is loaded.")
         else None);
      ]
  in
  let lines = if trend = [] then [] else [ div ~a:[ class_ "lines" ] trend ] in
  section (Some "Weight") (latest @ lines @ [ weight_form page ])

let week_section (today : Ui_today.t) =
  section (Some "Last 7 days")
    [
      div
        ~a:[ class_ "lines" ]
        [
          line (Ui_today_view.week_line today.last_7_days);
          line (Ui_today_view.maintenance_line today.implied_maintenance);
        ];
    ]

let view model =
  match model.page.phase with
  | Waiting ->
      Ui_kit.notice ~title:"Reading the day"
        ~body:"Waiting for today's numbers."
  | Unavailable reason ->
      Ui_kit.failure ~title:"Couldn't load the day"
        ~body:(Ui_format.sentence reason ^ " Nothing was changed.")
  | Showing today ->
      div
        ~a:[ class_ "today" ]
        [
          today_section model today;
          weight_section model today;
          week_section today;
        ]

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
    | Tick_after milliseconds ->
        Ui_bridge.after ~milliseconds (fun () ->
            send (Page (Tick (Ui_bridge.now ()))))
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
      (Ui_bridge.start ~name:"kcal-today" ~version:"1" ~on_event:(fun event ->
           send (Page (Host event))))

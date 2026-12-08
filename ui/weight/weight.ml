(* Weight: the weigh-ins from query_weights, and the means to remove a wrong
   one. Behaviour lives in Ui_weight_page; this file renders it and performs its
   effects. *)

open Vdom
module Page = Ui_weight_page
module View = Ui_weight_view
module Host_context = Ui_protocol.Host_context

type model = { page : Page.model; context : Host_context.t }
type msg = Page of Page.msg

let date context seconds =
  Ui_bridge.local_date ?time_zone:context.Host_context.time_zone
    ?locale:context.locale seconds

let weigh_in_row model (weigh_in : Ui_weight.weigh_in) =
  let page = model.page in
  let removal = Page.removal page weigh_in.id in
  let date = date model.context weigh_in.measured_at in
  let action =
    if page.editing then
      Some
        (Ui_kit.remove_button
           ~disabled:(Page.busy page && Ui_action.state removal <> Pending)
           ~label:"Remove" ~subject:("weigh-in of " ^ date) removal
           (Page (Press_remove weigh_in.id)))
    else None
  in
  (* The weight leads; the card's heading already says kg. *)
  Ui_kit.row
    ?tag:(View.source_note weigh_in.source)
    ?action
    ~below:(Ui_kit.action_failure removal)
    ~figure:(Ui_format.one_decimal weigh_in.weight_kg)
    ~label:date ()

let weights_view model (weights : Ui_weight.weigh_in list) =
  let page = model.page in
  let latest = List.nth weights (List.length weights - 1) in
  let aside =
    match View.change weights with
    | Some change ->
        let first = List.hd weights in
        Some
          (Printf.sprintf "%s since %s"
             (Ui_format.signed_kg change)
             (date model.context first.measured_at))
    | _ -> None
  (* Blue when the change heads for the target weight, red when it heads away. *)
  and aside_tone =
    Option.bind page.target_kg (fun target ->
        Option.map
          (function View.Toward -> Ui_kit.Good | Away -> Bad)
          (View.heading ~target weights))
  in
  let chart =
    match View.chart weights with
    | Some chart when List.length weights > 1 ->
        [
          div
            ~a:[ class_ "chart" ]
            [
              Ui_kit.weight_plot
                ?mark:(List.nth_opt chart.dots (List.length chart.dots - 1))
                ~label:"Weigh-ins and their trend" chart;
            ];
        ]
    | _ -> []
  in
  let rows = View.visible ~show_all:page.show_all weights in
  let count = List.length weights in
  let show_all =
    if count > List.length rows then
      [
        Ui_kit.text_button ~icon:Chevron_down
          ~label:(Printf.sprintf "Show all %d" count)
          (Page Toggle_show_all);
      ]
    else []
  in
  let buttons =
    if page.editing then
      show_all
      @ [
          Ui_kit.text_button ~primary:true ~icon:Check ~label:"Done"
            (Page Toggle_editing);
        ]
    else
      show_all
      @ [ Ui_kit.text_button ~icon:Pencil ~label:"Edit" (Page Toggle_editing) ]
  in
  div
    ~a:[ class_ "weight" ]
    ([
       Ui_kit.eyebrow "Weight";
       Ui_kit.hero ?aside ?aside_tone
         ~figure:(Ui_format.one_decimal latest.weight_kg)
         ~unit_:"kg" ();
     ]
    @ chart
    @ [
        Ui_kit.rows (List.map (weigh_in_row model) rows); Ui_kit.actions buttons;
      ])

let view model =
  match model.page.phase with
  | Waiting -> Ui_kit.skeleton ()
  | Unavailable reason ->
      Ui_kit.failure ~title:"Couldn't load weigh-ins"
        ~body:(Ui_format.sentence reason ^ " Nothing was changed.")
        ()
  | Showing [] ->
      Ui_kit.notice ~title:"No weigh-ins in this range"
        ~body:"Weights logged in the chat or from Withings show up here."
  | Showing weights -> weights_view model weights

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
      (Ui_bridge.start ~tools:[] ~name:"kcal-weight" ~version:"1"
         ~on_event:(fun event -> send (Page (Host event))))

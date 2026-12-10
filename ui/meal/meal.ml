(* The meal card: what was logged, and the means to remove what was not
   eaten. Behaviour lives in Ui_meal_page; this file renders it and performs
   its effects. *)

open Vdom
module Page = Ui_meal_page
module Host_context = Ui_protocol.Host_context

type model = { page : Page.model; context : Host_context.t }
type msg = Page of Page.msg

let local_time context seconds =
  Ui_bridge.local_time ?time_zone:context.Host_context.time_zone
    ?locale:context.locale seconds

(* In edit mode every item has a bin. A meal keeps at least one item, so the
   last one's bin deletes the meal. *)
let item_row model (meal : Ui_meal.meal) (item : Ui_meal.item) =
  let page = model.page in
  let control, press =
    if Page.can_remove_items meal then
      (Page.removal page item.id, Page.Press_remove item.id)
    else (page.deletion, Page.Press_delete)
  in
  let action =
    if page.editing then
      Some
        (Ui_kit.remove_button
           ~disabled:(Page.busy page && Ui_action.state control <> Pending)
           ~label:"Remove" ~subject:item.estimate.description control
           (Page press))
    else None
  in
  Ui_kit.row ?action
    ~below:(Ui_kit.action_failure control)
    ~figure:(Ui_format.thousands item.estimate.calories_kcal ^ " kcal")
    ~label:item.estimate.description ()

let meal_view model (meal : Ui_meal.meal) =
  let page = model.page in
  let count = List.length meal.items in
  let items =
    if page.show_all || page.editing then meal.items
    else List.filteri (fun i _ -> i < Page.shown_items) meal.items
  in
  let hidden = count - List.length items in
  let show_all =
    if hidden > 0 then
      [
        Ui_kit.text_button ~icon:Chevron_down
          ~label:(Printf.sprintf "Show all %d" count)
          (Page Toggle_show_all);
      ]
    else []
  and edit =
    if page.editing then
      Ui_kit.text_button ~primary:true ~icon:Check ~label:"Done"
        (Page Toggle_editing)
    else Ui_kit.text_button ~icon:Pencil ~label:"Edit" (Page Toggle_editing)
  in
  div
    ~a:[ class_ "meal" ]
    [
      Ui_kit.eyebrow
        (Ui_meal_view.title meal ^ ", " ^ local_time model.context meal.eaten_at);
      Ui_kit.hero
        ~aside:(Printf.sprintf "%.0f g protein" (Float.round meal.protein_g))
        ~figure:(Ui_format.thousands meal.calories_kcal)
        ~unit_:"kcal" ();
      Ui_kit.rows (List.map (item_row model meal) items);
      Ui_kit.actions (show_all @ [ edit ]);
    ]

let view model =
  match model.page.phase with
  | Waiting -> Ui_kit.skeleton ()
  | Unavailable reason ->
      Ui_kit.failure ~title:"Couldn't load the meal"
        ~body:(Ui_format.sentence reason ^ " Nothing was changed.")
        ()
  | Deleted meal ->
      Ui_kit.notice ~title:"Meal deleted"
        ~body:
          (Printf.sprintf "%s, %s, is no longer in the log."
             (Ui_meal_view.title meal)
             (Ui_format.kcal meal.calories_kcal))
  | Showing meal -> meal_view model meal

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
    | Offer_tools tools ->
        Option.iter (fun bridge -> Ui_bridge.offer_tools bridge tools) !bridge
    | Answer { call; text; is_error } ->
        Option.iter
          (fun bridge -> Ui_bridge.answer bridge call ~text ~is_error)
          !bridge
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
      (Ui_bridge.start ~tools:[ Page.refresh_tool ] ~name:"kcal-meal"
         ~version:"1" ~on_event:(fun event -> send (Page (Host event))))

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

let item_row model (meal : Ui_meal.meal) index (item : Ui_meal.item) =
  let page = model.page in
  let removable = page.editing && Page.can_remove_items meal in
  let removal = Page.removal page item.id in
  elt "li"
    ~a:[ class_ "row"; style "--i" (string_of_int (min index 6)) ]
    ([
       div
         ~a:[ class_ "row-main" ]
         ([
            elt "span"
              ~a:[ class_ "row-title" ]
              [ text item.estimate.description ];
            elt "span"
              ~a:[ class_ "row-value" ]
              [ text (Ui_format.kcal item.estimate.calories_kcal) ];
          ]
         @
         if removable then
           [
             Ui_kit.action_button
               ~disabled:(Page.busy page && Ui_action.state removal <> Pending)
               ~show_failure:false ~kind:Destructive ~label:"Remove"
               ~confirm_label:"Confirm" removal (Page (Press_remove item.id));
           ]
         else []);
       elt "p"
         ~a:[ class_ "row-detail" ]
         [ text (Ui_meal_view.item_detail item.estimate) ];
     ]
    @ Ui_kit.action_failure removal
    @
    match item.revisions with
    | [] -> []
    | revisions ->
        [
          elt "details"
            ~a:[ class_ "revisions" ]
            [
              elt "summary" [ text "edited" ];
              elt "ul"
                (List.map
                   (fun revision ->
                     elt "li" [ text (Ui_meal_view.revision_text revision) ])
                   (List.rev revisions));
            ];
        ])

let meal_view model (meal : Ui_meal.meal) =
  let page = model.page in
  div
    ~a:[ class_ "meal" ]
    ([
       elt "header"
         ~a:[ class_ "page-head" ]
         [
           div
             [
               elt "p"
                 ~a:[ class_ "eyebrow" ]
                 [
                   text
                     (Ui_meal_view.title meal ^ " \u{00b7} "
                     ^ local_time model.context meal.eaten_at);
                 ];
               elt "p"
                 ~a:[ class_ "headline" ]
                 [ text (Ui_format.kcal meal.calories_kcal) ];
               elt "p"
                 ~a:[ class_ "subline" ]
                 [
                   text
                     (Ui_meal_view.macro_line ~protein_g:meal.protein_g
                        ~carbs_g:meal.carbs_g ~fat_g:meal.fat_g);
                 ];
             ];
           Ui_kit.text_button
             ~label:(if page.editing then "Done" else "Edit")
             (Page Toggle_editing);
         ];
       elt "ul"
         ~a:[ class_ "rows" ]
         (List.mapi (item_row model meal) meal.items);
     ]
    @
    if page.editing then
      [
        div
          ~a:[ class_ "page-foot" ]
          [
            Ui_kit.action_button
              ~disabled:
                (Page.busy page && Ui_action.state page.deletion <> Pending)
              ~kind:Destructive ~label:"Delete meal"
              ~confirm_label:"Confirm delete" page.deletion (Page Press_delete);
          ];
      ]
    else [])

let view model =
  match model.page.phase with
  | Waiting ->
      Ui_kit.notice ~title:"Reading meal" ~body:"Waiting for the logged meal."
  | Unavailable reason ->
      Ui_kit.failure ~title:"Couldn't load the meal"
        ~body:(Ui_format.sentence reason ^ " Nothing was changed.")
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
      (Ui_bridge.start ~name:"kcal-meal" ~version:"1" ~on_event:(fun event ->
           send (Page (Host event))))

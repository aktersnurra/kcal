(* Today: where the day stands against its targets, and the eating window;
   opened by record_meal, the meal just logged too. Behaviour lives in
   Ui_today_page; this file renders it, keeps its clock ticking and makes its
   one call. *)

open Vdom
module Page = Ui_today_page

type model = Page.model
type msg = Page of Page.msg

(* Up to three rows: the meal just logged, protein, and the eating window. *)
let logged_row (meal : Ui_meal.meal) =
  Ui_kit.row ~mark:"Just logged"
    ~figure:(Ui_format.thousands meal.calories_kcal ^ " kcal")
    ~label:(Ui_meal_view.title meal) ()

let protein_row (today : Ui_today.t) =
  let eaten = Option.value today.today.protein_g ~default:0. in
  match today.protein_target_g with
  | Some target ->
      [
        Ui_kit.row
          ~figure:(Ui_today_view.protein_text ~eaten ~target)
          ~label:"Protein" ();
      ]
  | None when eaten > 0. ->
      [
        Ui_kit.row
          ~figure:(Printf.sprintf "%.0f g" (Float.round eaten))
          ~label:"Protein" ();
      ]
  | None -> []

let window_row model (today : Ui_today.t) =
  match today.eating_window with
  | Some window ->
      let row = Ui_today_view.window_row ~now:(Page.now model today) window in
      [ Ui_kit.row ~figure:row.value ~label:row.label () ]
  | None -> []

let day_view model (today : Ui_today.t) =
  let intake = today.today in
  let hero = Ui_today_view.hero intake in
  let calories =
    match intake.calorie_target_kcal with
    | Some target ->
        [
          Ui_kit.meter ~label:"Calories"
            ~value:(float_of_int (Option.value intake.calories_kcal ~default:0))
            ~target:(float_of_int target) ();
        ]
    | None -> []
  in
  let rows =
    List.map logged_row (Option.to_list model.Page.logged)
    @ protein_row today @ window_row model today
  in
  div
    ~a:[ class_ "today" ]
    ([
       Ui_kit.eyebrow "Today";
       Ui_kit.hero ?flag:hero.flag
         ?aside:(Ui_today_view.intake_aside intake)
         ~figure:hero.figure ~unit_:hero.unit_ ();
     ]
    @ calories
    @ if rows = [] then [] else [ Ui_kit.rows rows ])

let view (model : model) =
  match model.phase with
  | Waiting -> Ui_kit.skeleton ()
  | Unavailable reason ->
      Ui_kit.failure ~title:"Couldn't load the day"
        ~body:(Ui_format.sentence reason ^ " Nothing was changed.")
        ()
  | Showing today -> day_view model today

let () =
  let app = ref None in
  let send msg = Option.iter (fun app -> Vdom_blit.process app msg) !app in
  let bridge = ref None in
  let perform = function
    | Page.Tick_after milliseconds ->
        Ui_bridge.after ~milliseconds (fun () ->
            send (Page (Tick (Ui_bridge.now ()))))
    | Call_tool (tag, name, arguments) ->
        Option.iter
          (fun bridge -> Ui_bridge.call_tool bridge tag ~name ~arguments)
          !bridge
  in
  let update model (Page msg) =
    let model, effects = Page.update model msg in
    List.iter perform effects;
    model
  in
  let running =
    Vdom_blit.run (Vdom.simple_app ~init:Page.init ~update ~view ())
  in
  app := Some running;
  Js_browser.Element.append_child
    (Js_browser.Document.body Js_browser.document)
    (Vdom_blit.dom running);
  bridge :=
    Some
      (Ui_bridge.start ~tools:[] ~name:"kcal-today" ~version:"1"
         ~on_event:(fun event -> send (Page (Host event))))

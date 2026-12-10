type 'tag t = {
  mutable session : 'tag Ui_session.t;
  on_event : 'tag Ui_session.event -> unit;
  parent : Ojs.t;
}

let global name = Ojs.get_prop_ascii Ojs.global name
let json = global "JSON"

let console_warn text =
  ignore (Ojs.call (global "console") "warn" [| Ojs.string_to_js text |])

(* Hosts expect message objects, not strings. *)
let post bridge message =
  let value =
    Ojs.call json "parse" [| Ojs.string_to_js (Yojson.Safe.to_string message) |]
  in
  ignore
    (Ojs.call bridge.parent "postMessage" [| value; Ojs.string_to_js "*" |])

let document_element () =
  Ojs.get_prop_ascii (global "document") "documentElement"

let set_style_property element name value =
  ignore
    (Ojs.call
       (Ojs.get_prop_ascii element "style")
       "setProperty"
       [| Ojs.string_to_js name; Ojs.string_to_js value |])

let apply_host_context (context : Ui_protocol.Host_context.t) =
  let html = document_element () in
  (match context.theme with
  | Some theme ->
      ignore
        (Ojs.call html "setAttribute"
           [|
             Ojs.string_to_js "data-theme";
             Ojs.string_to_js
               (match theme with Light -> "light" | Dark -> "dark");
           |])
  | None -> ());
  List.iter
    (fun (name, value) -> set_style_property html name value)
    context.variables;
  match context.safe_area_insets with
  | Some { top; right; bottom; left } ->
      List.iter
        (fun (name, value) ->
          set_style_property html name (Printf.sprintf "%gpx" value))
        [
          ("--safe-top", top);
          ("--safe-right", right);
          ("--safe-bottom", bottom);
          ("--safe-left", left);
        ]
  | None -> ()

(* The page's natural height, measured the way the reference SDK does: let
   <html> size to its content for the measurement. *)
let measure () =
  let html = document_element () in
  let style = Ojs.get_prop_ascii html "style" in
  let previous = Ojs.get_prop_ascii style "height" in
  Ojs.set_prop_ascii style "height" (Ojs.string_to_js "max-content");
  let rect = Ojs.call html "getBoundingClientRect" [||] in
  let height = Ojs.float_of_js (Ojs.get_prop_ascii rect "height") in
  Ojs.set_prop_ascii style "height" previous;
  let width = Ojs.float_of_js (global "innerWidth") in
  (int_of_float (Float.ceil width), int_of_float (Float.ceil height))

let report_size_changes bridge =
  let last = ref (0, 0) and scheduled = ref false in
  let report () =
    scheduled := false;
    let ((width, height) as size) = measure () in
    if size <> !last then (
      last := size;
      post bridge (Ui_session.size_changed ~width ~height))
  in
  let schedule () =
    if not !scheduled then (
      scheduled := true;
      ignore
        (Ojs.call Ojs.global "requestAnimationFrame"
           [| Ojs.fun_to_js 1 (fun _ -> report ()) |]))
  in
  let observer =
    Ojs.new_obj (global "ResizeObserver")
      [| Ojs.fun_to_js 2 (fun _ _ -> schedule ()) |]
  in
  ignore (Ojs.call observer "observe" [| document_element () |]);
  ignore
    (Ojs.call observer "observe"
       [| Ojs.get_prop_ascii (global "document") "body" |]);
  schedule ()

let receive bridge data =
  let text = Ojs.string_of_js (Ojs.call json "stringify" [| data |]) in
  match Yojson.Safe.from_string text with
  | exception Yojson.Json_error error ->
      console_warn ("kcal: unreadable message: " ^ error)
  | message ->
      let session, outgoing, events =
        Ui_session.receive bridge.session message
      in
      bridge.session <- session;
      List.iter (post bridge) outgoing;
      List.iter
        (fun (event : _ Ui_session.event) ->
          (match event with
          | Ready context ->
              apply_host_context context;
              report_size_changes bridge
          | Context_changed context -> apply_host_context context
          | Protocol_error message -> console_warn ("kcal: " ^ message)
          | _ -> ());
          bridge.on_event event)
        events

let start ~tools ~name ~version ~on_event =
  let session, outgoing = Ui_session.start ~tools ~name ~version in
  let bridge = { session; on_event; parent = global "parent" } in
  ignore
    (Ojs.call Ojs.global "addEventListener"
       [|
         Ojs.string_to_js "message";
         Ojs.fun_to_js 1 (fun event ->
             (* Only the host frame speaks for the host. *)
             if Ojs.get_prop_ascii event "source" == bridge.parent then
               receive bridge (Ojs.get_prop_ascii event "data"));
       |]);
  List.iter (post bridge) outgoing;
  bridge

let call_tool bridge tag ~name ~arguments =
  let session, request =
    Ui_session.call_tool bridge.session tag ~name ~arguments
  in
  bridge.session <- session;
  post bridge request

let answer bridge call ~text ~is_error =
  post bridge (Ui_session.answer call ~text ~is_error)

let offer_tools bridge tools =
  let session, notification = Ui_session.offer_tools bridge.session tools in
  bridge.session <- session;
  post bridge notification

let update_model_context bridge ~text =
  let session, request = Ui_session.update_model_context bridge.session ~text in
  bridge.session <- session;
  post bridge request

let after ~milliseconds f =
  ignore
    (Ojs.call Ojs.global "setTimeout"
       [| Ojs.fun_to_js 1 (fun _ -> f ()); Ojs.int_to_js milliseconds |])

let format_date ~with_time ?time_zone ?locale seconds =
  let format time_zone =
    let options =
      Ojs.obj
        (Array.append
           [|
             ("weekday", Ojs.string_to_js "short");
             ("day", Ojs.string_to_js "numeric");
             ("month", Ojs.string_to_js "short");
           |]
           (if with_time then
              [|
                ("hour", Ojs.string_to_js "2-digit");
                ("minute", Ojs.string_to_js "2-digit");
              |]
            else [||])
        |> Array.append
             (match time_zone with
             | Some zone -> [| ("timeZone", Ojs.string_to_js zone) |]
             | None -> [||]))
    in
    let locale =
      match locale with
      | Some locale -> Ojs.string_to_js locale
      | None -> Ojs.null
    in
    let formatter =
      Ojs.new_obj
        (Ojs.get_prop_ascii (global "Intl") "DateTimeFormat")
        [| locale; options |]
    in
    let date =
      Ojs.new_obj (global "Date") [| Ojs.float_to_js (seconds *. 1000.) |]
    in
    Ojs.string_of_js (Ojs.call formatter "format" [| date |])
  in
  (* Intl rejects a zone it does not know with a RangeError. *)
  try format time_zone with _ -> format None

let local_time = format_date ~with_time:true
let local_date = format_date ~with_time:false
let now () = Ojs.float_of_js (Ojs.call (global "Date") "now" [||]) /. 1000.

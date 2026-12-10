module Host_context = Ui_protocol.Host_context

(* What a request we sent is waiting for. *)
type 'tag pending = Initialize | Tool_call of 'tag | Model_context
type app_tool = { name : string; title : string; description : string }
type app_call = Yojson.Safe.t

type 'tag t = {
  tools : app_tool list;
  ready : bool;
  next_id : int;
  pending : (int * 'tag pending) list;
  host_context : Host_context.t;
}

type 'tag event =
  | Ready of Host_context.t
  | Tool_input of Yojson.Safe.t
  | Tool_result of Ui_protocol.tool_result
  | Tool_cancelled of string option
  | Context_changed of Host_context.t
  | Call_finished of 'tag * Yojson.Safe.t
  | Call_failed of 'tag * string
  | App_tool_called of app_call * string
  | Teardown
  | Protocol_error of string

let protocol_version = "2026-01-26"

let request session pending ~method_ ~params =
  let id = session.next_id in
  ( { session with next_id = id + 1; pending = (id, pending) :: session.pending },
    `Assoc
      [
        ("jsonrpc", `String "2.0");
        ("id", `Int id);
        ("method", `String method_);
        ("params", params);
      ] )

let notification ~method_ params =
  `Assoc
    ([ ("jsonrpc", `String "2.0"); ("method", `String method_) ]
    @ match params with None -> [] | Some params -> [ ("params", params) ])

let reply id result =
  `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ]

let reply_error id ~code message =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", id);
      ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
    ]

let start ~tools ~name ~version =
  let session =
    {
      tools;
      ready = false;
      next_id = 1;
      pending = [];
      host_context = Host_context.empty;
    }
  in
  let session, initialize =
    request session Initialize ~method_:"ui/initialize"
      ~params:
        (`Assoc
           [
             ( "appInfo",
               `Assoc [ ("name", `String name); ("version", `String version) ]
             );
             ( "appCapabilities",
               `Assoc
                 (("availableDisplayModes", `List [ `String "inline" ])
                 ::
                 (if tools = [] then []
                  else [ ("tools", `Assoc [ ("listChanged", `Bool true) ]) ]))
             );
             ("protocolVersion", `String protocol_version);
           ])
  in
  (session, [ initialize ])

let tool_result ~text ~is_error =
  `Assoc
    [
      ( "content",
        `List [ `Assoc [ ("type", `String "text"); ("text", `String text) ] ] );
      ("isError", `Bool is_error);
    ]

let answer call ~text ~is_error = reply call (tool_result ~text ~is_error)

let tool_list tools =
  `Assoc
    [
      ( "tools",
        `List
          (List.map
             (fun tool ->
               `Assoc
                 [
                   ("name", `String tool.name);
                   ("title", `String tool.title);
                   ("description", `String tool.description);
                   ( "inputSchema",
                     `Assoc
                       [ ("type", `String "object"); ("properties", `Assoc []) ]
                   );
                 ])
             tools) );
    ]

let is_ready session = session.ready
let host_context session = session.host_context

let require_ready session operation =
  if not session.ready then
    invalid_arg ("Ui_session." ^ operation ^ ": the session is not ready")

let call_tool session tag ~name ~arguments =
  require_ready session "call_tool";
  request session (Tool_call tag) ~method_:"tools/call"
    ~params:(`Assoc [ ("name", `String name); ("arguments", arguments) ])

let offer_tools session tools =
  require_ready session "offer_tools";
  ( { session with tools },
    notification ~method_:"notifications/tools/list_changed" None )

let update_model_context session ~text =
  require_ready session "update_model_context";
  request session Model_context ~method_:"ui/update-model-context"
    ~params:
      (`Assoc
         [
           ( "content",
             `List
               [ `Assoc [ ("type", `String "text"); ("text", `String text) ] ]
           );
         ])

let size_changed ~width ~height =
  notification ~method_:"ui/notifications/size-changed"
    (Some (`Assoc [ ("width", `Int width); ("height", `Int height) ]))

(* The outcome of a tool call, as the page sees it: structured content, or
   why there is none. *)
let call_outcome tag = function
  | Error message -> Call_failed (tag, message)
  | Ok result -> (
      match Ui_protocol.tool_result result with
      | Error error -> Call_failed (tag, Ui_decode.error_to_string error)
      | Ok { is_error = true; text; _ } -> Call_failed (tag, text)
      | Ok { structured_content = Some content; _ } ->
          Call_finished (tag, content)
      | Ok { structured_content = None; _ } ->
          Call_failed (tag, "the result has no structured content"))

(* Our requests carry integer ids; a response to anything else, or to a
   request already answered, is not ours to act on. *)
let respond session id result =
  match id with
  | `Int id -> (
      match List.assoc_opt id session.pending with
      | None -> (session, [], [])
      | Some pending -> (
          let session =
            { session with pending = List.remove_assoc id session.pending }
          in
          match (pending, result) with
          | Initialize, Error message ->
              ( session,
                [],
                [ Protocol_error ("ui/initialize failed: " ^ message) ] )
          | Initialize, Ok result -> (
              match
                Ui_decode.field "hostContext" Host_context.decode result
              with
              | Error error ->
                  ( session,
                    [],
                    [
                      Protocol_error
                        ("ui/initialize result: "
                        ^ Ui_decode.error_to_string error);
                    ] )
              | Ok host_context ->
                  ( { session with ready = true; host_context },
                    [
                      notification ~method_:"ui/notifications/initialized" None;
                    ],
                    [ Ready host_context ] ))
          | Tool_call tag, result -> (session, [], [ call_outcome tag result ])
          | Model_context, Ok _ -> (session, [], [])
          | Model_context, Error message ->
              ( session,
                [],
                [
                  Protocol_error ("ui/update-model-context failed: " ^ message);
                ] )))
  | _ -> (session, [], [])

let receive session message =
  match Ui_protocol.decode message with
  | Error error ->
      (session, [], [ Protocol_error (Ui_decode.error_to_string error) ])
  | Ok (Response { id; result }) -> respond session id result
  | Ok (Request { id; request = Resource_teardown }) ->
      (session, [ reply id (`Assoc []) ], [ Teardown ])
  | Ok (Request { id; request = Tools_list }) ->
      (session, [ reply id (tool_list session.tools) ], [])
  | Ok (Request { id; request = Tools_call name }) ->
      if List.exists (fun tool -> String.equal tool.name name) session.tools
      then (session, [], [ App_tool_called (id, name) ])
      else
        ( session,
          [
            reply id
              (tool_result ~is_error:true
                 ~text:("This card has no tool named " ^ name ^ "."));
          ],
          [] )
  | Ok (Request { id; request = Other_request method_ }) ->
      ( session,
        [ reply_error id ~code:(-32601) ("Method not found: " ^ method_) ],
        [] )
  | Ok (Notification notification) -> (
      match notification with
      | Tool_input arguments -> (session, [], [ Tool_input arguments ])
      | Tool_result result -> (session, [], [ Tool_result result ])
      | Tool_cancelled reason -> (session, [], [ Tool_cancelled reason ])
      | Host_context_changed update ->
          let host_context = Host_context.merge session.host_context update in
          ({ session with host_context }, [], [ Context_changed host_context ])
      | Other_notification _ -> (session, [], []))

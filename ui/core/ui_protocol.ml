open Ui_decode

module Host_context = struct
  type theme = Light | Dark
  type insets = { top : float; right : float; bottom : float; left : float }

  type t = {
    theme : theme option;
    variables : (string * string) list;
    time_zone : string option;
    locale : string option;
    safe_area_insets : insets option;
  }

  let empty =
    {
      theme = None;
      variables = [];
      time_zone = None;
      locale = None;
      safe_area_insets = None;
    }

  let merge current update =
    let pick update current =
      match update with Some _ -> update | None -> current
    in
    let variables =
      List.fold_left
        (fun variables (name, value) ->
          if List.mem_assoc name variables then
            List.map
              (fun (existing, old) ->
                if String.equal existing name then (existing, value)
                else (existing, old))
              variables
          else variables @ [ (name, value) ])
        current.variables update.variables
    in
    {
      theme = pick update.theme current.theme;
      variables;
      time_zone = pick update.time_zone current.time_zone;
      locale = pick update.locale current.locale;
      safe_area_insets = pick update.safe_area_insets current.safe_area_insets;
    }

  let theme json =
    let* name = string json in
    match name with
    | "light" -> Ok Light
    | "dark" -> Ok Dark
    | _ -> fail "light or dark"

  let insets json =
    let* top = field "top" number json in
    let* right = field "right" number json in
    let* bottom = field "bottom" number json in
    let* left = field "left" number json in
    Ok { top; right; bottom; left }

  (* A variable the host leaves undefined arrives as null or not at all. *)
  let variables = function
    | `Assoc fields ->
        let rec go acc = function
          | [] -> Ok (List.rev acc)
          | (_, `Null) :: rest -> go acc rest
          | (name, `String value) :: rest -> go ((name, value) :: acc) rest
          | (name, _) :: _ ->
              field name (fun _ -> fail "a string or null") (`Assoc fields)
        in
        go [] fields
    | _ -> fail "an object"

  let decode json =
    let* theme = field_opt "theme" theme json in
    let* variables =
      field_opt "styles" (field_opt "variables" variables) json
    in
    let* time_zone = field_opt "timeZone" string json in
    let* locale = field_opt "locale" string json in
    let* safe_area_insets = field_opt "safeAreaInsets" insets json in
    Ok
      {
        theme;
        variables = Option.value (Option.join variables) ~default:[];
        time_zone;
        locale;
        safe_area_insets;
      }
end

type tool_result = {
  is_error : bool;
  structured_content : Yojson.Safe.t option;
  text : string;
}

(* Non-text blocks are skipped; the page shows only text. *)
let content_text blocks =
  List.filter_map
    (function
      | `Assoc fields -> (
          match
            (List.assoc_opt "type" fields, List.assoc_opt "text" fields)
          with
          | Some (`String "text"), Some (`String text) -> Some text
          | _ -> None)
      | _ -> None)
    blocks
  |> String.concat "\n"

let tool_result json =
  let* blocks = field_opt "content" (list Result.ok) json in
  let* is_error = field_opt "isError" bool json in
  let* structured_content = field_opt "structuredContent" Result.ok json in
  Ok
    {
      is_error = Option.value is_error ~default:false;
      structured_content;
      text = content_text (Option.value blocks ~default:[]);
    }

type notification =
  | Tool_input of Yojson.Safe.t
  | Tool_result of tool_result
  | Tool_cancelled of string option
  | Host_context_changed of Host_context.t
  | Other_notification of string

type request =
  | Resource_teardown
  | Tools_list  (** The model asks for the tools the page offers. *)
  | Tools_call of string  (** The model calls one by name. *)
  | Other_request of string

type incoming =
  | Response of { id : Yojson.Safe.t; result : (Yojson.Safe.t, string) result }
  | Notification of notification
  | Request of { id : Yojson.Safe.t; request : request }

(* A message's params, which JSON-RPC lets the host leave out. *)
let params decode json =
  let* params = field_opt "params" decode json in
  match params with Some params -> Ok params | None -> decode (`Assoc [])

let notification method_ json =
  match method_ with
  | "ui/notifications/tool-input" ->
      let* arguments = params (field_opt "arguments" Result.ok) json in
      Ok (Tool_input (Option.value arguments ~default:(`Assoc [])))
  | "ui/notifications/tool-result" ->
      Result.map (fun r -> Tool_result r) (params tool_result json)
  | "ui/notifications/tool-cancelled" ->
      Result.map
        (fun reason -> Tool_cancelled reason)
        (params (field_opt "reason" string) json)
  | "ui/notifications/host-context-changed" ->
      Result.map
        (fun context -> Host_context_changed context)
        (params Host_context.decode json)
  | other -> Ok (Other_notification other)

let decode json =
  let* version = field "jsonrpc" string json in
  if not (String.equal version "2.0") then
    field "jsonrpc" (fun _ -> fail "2.0") json
  else
    let* method_ = field_opt "method" string json in
    let* id = field_opt "id" Result.ok json in
    match (method_, id) with
    | Some method_, None ->
        Result.map (fun n -> Notification n) (notification method_ json)
    | Some method_, Some id ->
        let* request =
          match method_ with
          | "ui/resource-teardown" -> Ok Resource_teardown
          | "tools/list" -> Ok Tools_list
          | "tools/call" ->
              Result.map
                (fun name -> Tools_call name)
                (params (field "name" string) json)
          | other -> Ok (Other_request other)
        in
        Ok (Request { id; request })
    | None, Some id -> (
        let* error = field_opt "error" (field "message" string) json in
        match error with
        | Some message -> Ok (Response { id; result = Error message })
        | None ->
            let* result = field "result" Result.ok json in
            Ok (Response { id; result = Ok result }))
    | None, None -> fail "a request, notification or response"

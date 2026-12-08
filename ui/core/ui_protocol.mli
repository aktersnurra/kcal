(** The MCP Apps messages a page receives from its host (spec 2026-01-26). *)

module Host_context : sig
  type theme = Light | Dark
  type insets = { top : float; right : float; bottom : float; left : float }

  type t = {
    theme : theme option;
    variables : (string * string) list;
        (** CSS custom properties, such as [--color-text-primary]. *)
    time_zone : string option;  (** IANA. *)
    locale : string option;  (** BCP 47. *)
    safe_area_insets : insets option;
  }

  val empty : t

  val merge : t -> t -> t
  (** [merge current update]: what [update] sets replaces [current]'s; variables
      merge by name. *)

  val decode : t Ui_decode.t
  (** Fields the page does not use are ignored. *)
end

type tool_result = {
  is_error : bool;
  structured_content : Yojson.Safe.t option;
  text : string;  (** The text content blocks, joined by newlines. *)
}

val tool_result : tool_result Ui_decode.t
(** A [CallToolResult]. *)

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
      (** The error side carries the JSON-RPC error's message. *)
  | Notification of notification
  | Request of { id : Yojson.Safe.t; request : request }

val decode : incoming Ui_decode.t
(** A JSON-RPC 2.0 message from the host. *)

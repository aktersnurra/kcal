(** A page's side of the MCP Apps conversation with its host, without effects:
    each step returns the messages to post and the events for the page.

    ['tag] is the page's own label for a tool call, returned with its outcome.
*)

type 'tag t

type 'tag event =
  | Ready of Ui_protocol.Host_context.t
  | Tool_input of Yojson.Safe.t
  | Tool_result of Ui_protocol.tool_result
  | Tool_cancelled of string option
  | Context_changed of Ui_protocol.Host_context.t  (** The merged context. *)
  | Call_finished of 'tag * Yojson.Safe.t
      (** A tool call succeeded; its structured content. *)
  | Call_failed of 'tag * string
      (** A tool call failed: a protocol error, a tool error, or a result
          without structured content. *)
  | Teardown
  | Protocol_error of string
      (** A message that is not valid, or a failed handshake or context update.
      *)

val protocol_version : string

val start : name:string -> version:string -> 'tag t * Yojson.Safe.t list
(** The session and its [ui/initialize] request. *)

val receive :
  'tag t -> Yojson.Safe.t -> 'tag t * Yojson.Safe.t list * 'tag event list
(** Handle one message from the host. *)

val is_ready : 'tag t -> bool
val host_context : 'tag t -> Ui_protocol.Host_context.t

val call_tool :
  'tag t ->
  'tag ->
  name:string ->
  arguments:Yojson.Safe.t ->
  'tag t * Yojson.Safe.t
(** A [tools/call] request. Raises [Invalid_argument] before [Ready]: the host
    accepts nothing but the handshake until then. *)

val update_model_context : 'tag t -> text:string -> 'tag t * Yojson.Safe.t
(** A [ui/update-model-context] request telling the model what the user changed.
    Raises [Invalid_argument] before [Ready]. *)

val size_changed : width:int -> height:int -> Yojson.Safe.t
(** A [ui/notifications/size-changed] notification. *)

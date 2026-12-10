(** A page's side of the MCP Apps conversation with its host, without effects:
    each step returns the messages to post and the events for the page.

    ['tag] is the page's own label for a tool call, returned with its outcome.
*)

type 'tag t

type app_tool = { name : string; title : string; description : string }
(** A tool the page offers the model while it is open. It takes no arguments.
    Claude sees the first line of [description]; [title] names it when the user
    is asked to approve a call. *)

type app_call
(** The model's call to one of the page's tools, answered once with {!answer}.
*)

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
  | App_tool_called of app_call * string
      (** The model called the page's tool with this name. *)
  | Teardown
  | Protocol_error of string
      (** A message that is not valid, or a failed handshake or context update.
      *)

val protocol_version : string

val start :
  tools:app_tool list ->
  name:string ->
  version:string ->
  'tag t * Yojson.Safe.t list
(** The session and its [ui/initialize] request, which declares [tools] when
    there are any. *)

val answer : app_call -> text:string -> is_error:bool -> Yojson.Safe.t
(** The reply to the model's call: [text] is what the model reads. *)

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

val offer_tools : 'tag t -> app_tool list -> 'tag t * Yojson.Safe.t
(** Replace the page's tools; the notification tells the host to list them
    again. Raises [Invalid_argument] before [Ready]. *)

val update_model_context : 'tag t -> text:string -> 'tag t * Yojson.Safe.t
(** A [ui/update-model-context] request telling the model what the user changed.
    Raises [Invalid_argument] before [Ready]. *)

val size_changed : width:int -> height:int -> Yojson.Safe.t
(** A [ui/notifications/size-changed] notification. *)

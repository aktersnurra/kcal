(** Connects a page to its MCP Apps host. *)

type 'tag t

val start :
  tools:Ui_session.app_tool list ->
  name:string ->
  version:string ->
  on_event:('tag Ui_session.event -> unit) ->
  'tag t
(** Listen for the host's messages (only from [window.parent]), send
    [ui/initialize], and once ready apply the host's theme and report the page's
    size whenever it changes. Every session event, including [Ready] and
    [Context_changed] after the theme is applied, goes to [on_event]. The model
    may call [tools] while the page is open; each call arrives as
    [App_tool_called] and is answered with {!answer}. *)

val call_tool : 'tag t -> 'tag -> name:string -> arguments:Yojson.Safe.t -> unit
(** The outcome arrives as [Call_finished] or [Call_failed] with ['tag]. *)

val answer :
  'tag t -> Ui_session.app_call -> text:string -> is_error:bool -> unit

val offer_tools : 'tag t -> Ui_session.app_tool list -> unit
val update_model_context : 'tag t -> text:string -> unit

val after : milliseconds:int -> (unit -> unit) -> unit
(** Run once after a delay. *)

val local_time : ?time_zone:string -> ?locale:string -> float -> string
(** A Unix time as a short local date and time, such as ["Sun 7 Dec, 08:12"], in
    [time_zone] (IANA) or the browser's own zone when it is absent or unknown.
*)

val local_date : ?time_zone:string -> ?locale:string -> float -> string
(** Like {!local_time} without the time: ["Mon 7 Dec"]. *)

val now : unit -> float
(** The browser's clock, in Unix seconds. *)

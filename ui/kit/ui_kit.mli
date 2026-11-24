(** Components every page shares; their styles live in ui/shell.html. *)

val action_button :
  ?disabled:bool ->
  ?show_failure:bool ->
  kind:Ui_action.kind ->
  label:string ->
  confirm_label:string ->
  Ui_action.t ->
  'msg ->
  'msg Vdom.vdom
(** A button for a tool call. It shows [confirm_label] while confirming, a
    spinner and is disabled while pending, and the failure below itself.
    [disabled] (default false) holds it while another action runs. With
    [show_failure:false] the caller places {!action_failure} itself. *)

val action_failure : Ui_action.t -> 'msg Vdom.vdom list
(** The failure of the last call, announced; empty unless it failed. *)

val text_button : label:string -> 'msg -> 'msg Vdom.vdom
(** A quiet button for a secondary action. *)

val meter :
  label:string -> value:float -> target:float -> text:string -> 'msg Vdom.vdom
(** [value] against [target] as a bar, with [text] beside the label; a value
    over target is marked. *)

val stat :
  ?label:string -> value:string -> ?detail:string -> unit -> 'msg Vdom.vdom

val notice : title:string -> body:string -> 'msg Vdom.vdom
(** An empty or waiting state. *)

val failure : title:string -> body:string -> 'msg Vdom.vdom
(** Something went wrong; announced to assistive technology. *)

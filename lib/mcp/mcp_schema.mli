val tools : Yojson.Safe.t list

val resources : Yojson.Safe.t list
(** The MCP Apps pages, as [resources/list] entries. *)

val read_resource : string -> Yojson.Safe.t option
(** The [resources/read] content for a page's [ui://] URI, or [None] when no
    page has it. *)

(** The MCP App pages: each a complete HTML document with its script inline,
    served as a [ui://kcal/...] resource. *)

val today : string
(** Opened by [get_context] and [record_meal]. *)

val trends : string
(** Opened by [get_daily_series]. *)

val meal : string
(** Opened by [get_meal]. *)

val weight : string
(** Opened by [query_weights]. *)

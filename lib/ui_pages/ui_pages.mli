(** The MCP App pages: each a complete HTML document with its script inline,
    served as a [ui://kcal/...] resource. *)

val today : string
(** Opened by [get_context]. *)

val trends : string
(** Opened by [get_daily_series] and [query_weights]. *)

val meal : string
(** Opened by [record_meal], [get_meal] and the meal edit tools. *)

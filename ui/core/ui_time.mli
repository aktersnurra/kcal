(** Time arithmetic a page needs without a time-zone database. *)

val of_rfc3339 : string -> float option
(** Seconds since the Unix epoch for [YYYY-MM-DDTHH:MM:SS], with optional
    fractional seconds, and [Z] or a [+HH:MM]/[-HH:MM] offset. *)

val countdown : now:float -> until:float -> string
(** Time left until [until], as ["2 h 15 min"], ["15 min"], ["under a minute"],
    or ["now"] once it has passed. *)

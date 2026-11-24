(** Chart geometry: mapping values into a plot area. *)

type scale

val scale : domain:float * float -> range:float * float -> scale
(** A linear map from [domain] onto [range]. A zero-width domain maps every
    value to the middle of the range. *)

val apply : scale -> float -> float

val domain : ?min_span:float -> float list -> (float * float) option
(** The values' extent widened by 5% on each side and to at least [min_span]
    (default 1.0) around its middle; [None] when there are no values. *)

val segments :
  x:scale -> y:scale -> (float * float option) list -> (float * float) list list
(** The points of a series in plot coordinates, split into runs wherever a value
    is missing: a missing value never becomes a point. *)

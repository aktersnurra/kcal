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

val plot_width : float
(** Charts are drawn in a box this wide, each giving its own height. *)

val kg_ticks : float list -> (int * float) list
(** Round kilograms covering the values and at least 2 kg, top first, each with
    its share of the way down from the top (0 to 1). At most five ticks. *)

type weight_chart = {
  height : float;
  ticks : (int * float) list;  (** Round kilograms and their heights. *)
  dots : (float * float) list;  (** A dot per reading, oldest first. *)
  line : (float * float) list;  (** The line drawn through them. *)
}

val weight_chart :
  height:float ->
  x:scale ->
  line:(float * float) list ->
  (float * float) list ->
  weight_chart option
(** Readings and a [line] of (position, kg) in a [height] tall plot whose kg
    range is {!kg_ticks}'; [None] without readings. *)

val line_path : (float * float) list -> string
(** An SVG path through the points. *)

val area_path : bottom:float -> (float * float) list -> string
(** The region between the line through the points and [bottom], for shading
    under a line. *)

val dot_path : (float * float) list -> string
(** An SVG path of zero-length segments: with round caps, a dot per point. *)

val bar_path : x:float -> width:float -> top:float -> bottom:float -> string
(** A bar from [bottom] up to [top] with its top corners rounded by up to 3. *)

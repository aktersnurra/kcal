(** Components every page shares; their styles live in ui/shell.html. *)

type icon = Chevron_down | Pencil | Check

val action_failure : Ui_action.t -> 'msg Vdom.vdom list
(** The failure of the last call, announced; empty unless it failed. *)

val remove_button :
  ?disabled:bool ->
  label:string ->
  subject:string ->
  Ui_action.t ->
  'msg ->
  'msg Vdom.vdom
(** A row's remove action: a bin icon named [label] and the row's [subject]. The
    first press turns it into a red pill reading [label]; the second calls, then
    it spins while the call runs. *)

val text_button :
  ?primary:bool -> ?icon:icon -> label:string -> 'msg -> 'msg Vdom.vdom
(** A button that is not a tool call: a tinted pill, or accent-filled when
    [primary], with an optional [icon] before the label. *)

val actions : 'msg Vdom.vdom list -> 'msg Vdom.vdom
(** A card's buttons, in a row at its foot. *)

val eyebrow : string -> 'msg Vdom.vdom
(** What the card is about, above its figure. *)

type tone = Good | Bad

val hero :
  ?flag:string ->
  ?aside:string ->
  ?aside_tone:tone ->
  figure:string ->
  unit_:string ->
  unit ->
  'msg Vdom.vdom
(** The card's one figure with its unit beside it, and [aside] at the far end of
    the line. With [flag] (["over"]) after the unit, the figure turns red.
    [aside_tone] colours the aside blue for good news, red for bad. *)

val meter :
  label:string -> value:float -> target:float -> unit -> 'msg Vdom.vdom
(** [value] against [target] as a bar, drawn like a day in Trends: under target
    the track is the target; over it the bar is [value], in the over colour past
    the target. *)

val row :
  ?mark:string ->
  ?tag:string ->
  ?action:'msg Vdom.vdom ->
  ?below:'msg Vdom.vdom list ->
  figure:string ->
  label:string ->
  unit ->
  'msg Vdom.vdom
(** A list row: [figure] first, [label] in grey on the right with [tag] as a
    small pill before it, then [action]. [mark] adds a dot after the figure,
    titled with it; [below] goes under the row. *)

val rows : 'msg Vdom.vdom list -> 'msg Vdom.vdom
(** A list of {!row}s. *)

val svg :
  string -> (string * string) list -> 'msg Vdom.vdom list -> 'msg Vdom.vdom
(** An SVG element; its attributes are set as attributes. *)

val svg_path : string -> string -> 'msg Vdom.vdom
(** A path with this class and [d]. *)

val plot : label:string -> height:float -> 'msg Vdom.vdom list -> 'msg Vdom.vdom
(** A {!Ui_chart.plot_width} by [height] plot of these shapes. *)

val gridlines : float list -> 'msg Vdom.vdom
(** Hairlines across the plot at these heights. *)

val chart_row :
  height:float ->
  labels:(string * float) list ->
  'msg Vdom.vdom ->
  'msg Vdom.vdom
(** A plot with values on its right, each at its height. *)

val axis : (float * string * bool) list -> 'msg Vdom.vdom
(** Labels centred under these positions across the plot; a label marked [false]
    is faint, for a day with nothing in it. *)

val weight_plot :
  ?scale:bool ->
  ?mark:float * float ->
  label:string ->
  Ui_chart.weight_chart ->
  'msg Vdom.vdom
(** Readings as quiet dots with the line through them, and [mark] (the latest
    reading) as a larger accent dot. With [scale] (default true), round
    kilograms on the right with their gridlines. *)

val skeleton : unit -> 'msg Vdom.vdom
(** A card's shape while its numbers load. *)

val notice : title:string -> body:string -> 'msg Vdom.vdom
(** An empty state. *)

val failure :
  ?retry:'msg -> title:string -> body:string -> unit -> 'msg Vdom.vdom
(** Something went wrong; announced to assistive technology, with a Retry button
    when [retry] is given. *)

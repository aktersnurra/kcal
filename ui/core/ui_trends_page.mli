(** The Trends page's behaviour, without effects: it only shows. *)

(** The page calls no tools. *)
type tag = |

type model = Waiting | Showing of Ui_trends.t | Unavailable of string
type msg = Host of tag Ui_session.event

val init : model
val update : model -> msg -> model

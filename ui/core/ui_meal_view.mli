(** Text for the meal card. *)

val title : Ui_meal.meal -> string
(** The label, capitalized, or ["Meal"]. *)

val removed_item_context :
  before:Ui_meal.meal -> item:Ui_meal.item -> after:Ui_meal.meal -> string
(** What the model is told after the user removed [item]. *)

val deleted_meal_context : Ui_meal.meal -> string
(** What the model is told after the user deleted the meal. *)

val shown_context : Ui_meal.meal -> string
(** What the model is told after the card shows the meal again. *)

val deleted_meal_shown : Ui_meal.meal -> string
(** The answer to [refresh] on a card that shows a deleted meal. *)

(** Text for the meal card. *)

val title : Ui_meal.meal -> string
(** The label, capitalized, or ["Meal"]. *)

val macro_line :
  protein_g:float -> carbs_g:float option -> fat_g:float option -> string
(** ["21.4 g protein · 80.2 g carbs · 14.1 g fat"], leaving out unknown values.
*)

val rough_below : float
(** Confidence under this marks an item as a rough estimate. *)

val item_detail : Ui_meal.estimate -> string
(** The item's macros, then ["rough estimate"] when confidence is low, then its
    source when given. *)

val revision_text : Ui_meal.revision -> string
(** ["was 200 kcal · bigger bowl"]. *)

val removed_item_context :
  before:Ui_meal.meal -> item:Ui_meal.item -> after:Ui_meal.meal -> string
(** What the model is told after the user removed [item]. *)

val deleted_meal_context : Ui_meal.meal -> string
(** What the model is told after the user deleted the meal. *)

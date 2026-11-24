(** The meal card's model, from the meal tools and [delete_meal]. *)

type estimate = {
  description : string;
  calories_kcal : int;
  protein_g : float;
  carbs_g : float option;
  fat_g : float option;
  confidence : float option;
  estimate_source : string option;
  notes : string option;
}

type revision = {
  revision : int;
  revised_at : float;
  reason : string option;
  previous : estimate;
}

type item = {
  id : string;
  estimate : estimate;
  revisions : revision list;  (** Empty unless the result carries them. *)
}

type meal = {
  id : string;
  eaten_at : float;
  label : string option;
  calories_kcal : int;
  protein_g : float;
  carbs_g : float option;
  fat_g : float option;
  items : item list;
}

type t = Meal of meal | Deleted

val decode : t Ui_decode.t
(** [Deleted] for [delete_meal]'s [{"deleted": true}]. *)

(** The Today page's model, from [get_context]. *)

type intake = {
  date : string;
  meal_count : int;
  calories_kcal : int option;
  protein_g : float option;
  calorie_target_kcal : int option;
  remaining_kcal : int option;
  remaining_protein_g : float option;
}

type eating_window_status = Open_until of float | Closed_until of float

type eating_window = {
  status : eating_window_status;
  hours_since_last_meal : float option;
  opens : string;  (** The window's start, "HH:MM" local. *)
  closes : string;  (** Its end. *)
}

type t = {
  now : float;
  timezone : string;
  protein_target_g : float option;
  today : intake;
  eating_window : eating_window option;
}

val decode : t Ui_decode.t

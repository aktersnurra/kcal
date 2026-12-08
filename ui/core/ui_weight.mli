(** The Weight page's model, from [query_weights]. *)

type weigh_in = {
  id : string;
  measured_at : float;
  weight_kg : float;
  source : string;
}

type t = {
  weights : weigh_in list;  (** Oldest first. *)
  target_kg : float option;  (** The goal's target weight, if set. *)
}

val decode : t Ui_decode.t

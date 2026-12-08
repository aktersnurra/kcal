open Ui_decode

type weigh_in = {
  id : string;
  measured_at : float;
  weight_kg : float;
  source : string;
}

let weigh_in json =
  let* id = field "id" string json in
  let* measured_at = field "measured_at" timestamp json in
  let* weight_kg = field "weight_kg" number json in
  let* source = field "source" string json in
  Ok { id; measured_at; weight_kg; source }

type t = { weights : weigh_in list; target_kg : float option }

let decode json =
  let* weights = field "weights" (list weigh_in) json in
  let* target_kg = field "target_weight_kg" (nullable number) json in
  Ok { weights; target_kg }

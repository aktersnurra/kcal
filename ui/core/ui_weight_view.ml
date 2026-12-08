let latest weights =
  List.fold_left (fun _ weigh_in -> Some weigh_in) None weights

(* An exponential moving average that weighs a reading by the days since the
   last one, as a 7-day average would. *)
let trend (weights : Ui_weight.weigh_in list) =
  let per_day = 2. /. (7. +. 1.) in
  let seed =
    let first = List.filteri (fun i _ -> i < 3) weights in
    List.fold_left
      (fun sum (w : Ui_weight.weigh_in) -> sum +. w.weight_kg)
      0. first
    /. float_of_int (max 1 (List.length first))
  in
  let _, points =
    List.fold_left
      (fun (previous, points) (w : Ui_weight.weigh_in) ->
        let value =
          match previous with
          | None -> seed
          | Some (at, value) ->
              let days = Float.max 0. ((w.measured_at -. at) /. 86400.) in
              let alpha = 1. -. ((1. -. per_day) ** Float.max days 1.) in
              value +. (alpha *. (w.weight_kg -. value))
        in
        (Some (w.measured_at, value), (w.measured_at, value) :: points))
      (None, []) weights
  in
  List.rev points

let change weights =
  match (weights, latest weights) with
  | (first : Ui_weight.weigh_in) :: _ :: _, Some last ->
      Some (last.weight_kg -. first.weight_kg)
  | _ -> None

let trend_from = 10
let shown_rows = 3

type heading = Toward | Away

let heading ~target weights =
  match (weights, latest weights) with
  | (first : Ui_weight.weigh_in) :: _ :: _, Some (last : Ui_weight.weigh_in) ->
      let before = Float.abs (first.weight_kg -. target)
      and now = Float.abs (last.weight_kg -. target) in
      if now < before then Some Toward
      else if now > before then Some Away
      else None
  | _ -> None

let visible ~show_all weights =
  let newest = List.rev weights in
  if show_all then newest else List.filteri (fun i _ -> i < shown_rows) newest

let source_note = function "withings" -> Some "Withings" | _ -> None

let deleted_context (weigh_in : Ui_weight.weigh_in) =
  Printf.sprintf "The user deleted weigh-in %s (%s)." weigh_in.id
    (Ui_format.kg weigh_in.weight_kg)

let chart weights =
  match (weights, latest weights) with
  | (first : Ui_weight.weigh_in) :: _, Some last ->
      let inset = 8. in
      let readings =
        List.map
          (fun (w : Ui_weight.weigh_in) -> (w.measured_at, w.weight_kg))
          weights
      in
      Ui_chart.weight_chart ~height:120.
        ~x:
          (Ui_chart.scale
             ~domain:(first.measured_at, last.measured_at)
             ~range:(inset, Ui_chart.plot_width -. inset))
        ~line:
          (if List.length weights >= trend_from then trend weights else readings)
        readings
  | _ -> None

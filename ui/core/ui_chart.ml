type scale = {
  domain_low : float;
  domain_high : float;
  range_low : float;
  range_high : float;
}

let scale ~domain:(domain_low, domain_high) ~range:(range_low, range_high) =
  { domain_low; domain_high; range_low; range_high }

let apply scale value =
  let width = scale.domain_high -. scale.domain_low in
  if width = 0. then (scale.range_low +. scale.range_high) /. 2.
  else
    let t = (value -. scale.domain_low) /. width in
    scale.range_low +. (t *. (scale.range_high -. scale.range_low))

let domain ?(min_span = 1.0) values =
  match values with
  | [] -> None
  | first :: rest ->
      let low = List.fold_left Float.min first rest
      and high = List.fold_left Float.max first rest in
      let padding = (high -. low) *. 0.05 in
      let low = low -. padding and high = high +. padding in
      if high -. low >= min_span then Some (low, high)
      else
        let middle = (low +. high) /. 2. in
        Some (middle -. (min_span /. 2.), middle +. (min_span /. 2.))

let segments ~x ~y series =
  let close run runs = if run = [] then runs else List.rev run :: runs in
  let run, runs =
    List.fold_left
      (fun (run, runs) (at, value) ->
        match value with
        | None -> ([], close run runs)
        | Some value -> ((apply x at, apply y value) :: run, runs))
      ([], []) series
  in
  List.rev (close run runs)

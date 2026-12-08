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

let plot_width = 600.

(* Round kilograms spanning at least 2 kg, stepped so there are at most four
   gaps between ticks. *)
let kg_bounds values =
  let low = List.fold_left Float.min Float.infinity values
  and high = List.fold_left Float.max Float.neg_infinity values in
  let low, high =
    if high -. low >= 2. then (low, high)
    else
      let middle = (low +. high) /. 2. in
      (middle -. 1., middle +. 1.)
  in
  let step =
    List.find
      (fun step ->
        let step = float_of_int step in
        Float.ceil (high /. step) -. Float.floor (low /. step) <= 4.)
      [ 1; 2; 5; 10; 20; 50; 100 ]
  in
  let low = Float.to_int (Float.floor (low /. float_of_int step)) * step
  and high = Float.to_int (Float.ceil (high /. float_of_int step)) * step in
  (low, high, step)

let kg_ticks values =
  let low, high, step = kg_bounds values in
  let span = float_of_int (high - low) in
  List.init
    (((high - low) / step) + 1)
    (fun i ->
      let kg = high - (i * step) in
      (kg, float_of_int (high - kg) /. span))

type weight_chart = {
  height : float;
  ticks : (int * float) list;
  dots : (float * float) list;
  line : (float * float) list;
}

let weight_chart ~height ~x ~line readings =
  match readings with
  | [] -> None
  | _ ->
      let values = List.map snd (readings @ line) in
      let low, high, _ = kg_bounds values in
      let y =
        scale ~domain:(float_of_int low, float_of_int high) ~range:(height, 0.)
      in
      let place = List.map (fun (at, kg) -> (apply x at, apply y kg)) in
      Some
        {
          height;
          ticks =
            List.map
              (fun (kg, share) -> (kg, share *. height))
              (kg_ticks values);
          dots = place readings;
          line = place line;
        }

let point (x, y) = Printf.sprintf "%g %g" x y

let line_path = function
  | [] -> ""
  | first :: rest ->
      String.concat ""
        (("M" ^ point first) :: List.map (fun p -> "L" ^ point p) rest)

let area_path ~bottom points =
  match (points, List.rev points) with
  | (first_x, _) :: _, (last_x, _) :: _ ->
      line_path points ^ "L"
      ^ point (last_x, bottom)
      ^ "L"
      ^ point (first_x, bottom)
      ^ "Z"
  | _ -> ""

let dot_path points =
  String.concat "" (List.map (fun p -> "M" ^ point p ^ "h0") points)

let bar_path ~x ~width ~top ~bottom =
  let radius = Float.min 3. (Float.min (width /. 2.) (bottom -. top)) in
  if radius <= 0. then
    Printf.sprintf "M%g %gV%gH%gV%gZ" x bottom top (x +. width) bottom
  else
    Printf.sprintf "M%g %gV%gA%g %g 0 0 1 %g %gH%gA%g %g 0 0 1 %g %gV%gZ" x
      bottom (top +. radius) radius radius (x +. radius) top
      (x +. width -. radius)
      radius radius (x +. width) (top +. radius) bottom

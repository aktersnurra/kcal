let separator = " \u{00b7} "

let months =
  [|
    "Jan";
    "Feb";
    "Mar";
    "Apr";
    "May";
    "Jun";
    "Jul";
    "Aug";
    "Sep";
    "Oct";
    "Nov";
    "Dec";
  |]

let date_label date =
  match List.map int_of_string_opt (String.split_on_char '-' date) with
  | [ Some _; Some month; Some day ] when month >= 1 && month <= 12 ->
      Printf.sprintf "%d %s" day months.(month - 1)
  | _ -> date

let range_label ~from_date ~to_date =
  if String.equal from_date to_date then date_label from_date
  else date_label from_date ^ " \u{2013} " ^ date_label to_date

let logged days =
  List.filter_map (fun (day : Ui_trends.day) -> day.calories_kcal) days

let days_headline days =
  match logged days with
  | [] -> "Nothing logged"
  | kcal ->
      let total = List.fold_left ( + ) 0 kcal in
      Printf.sprintf "avg %d kcal"
        (Float.to_int
           (Float.round (float_of_int total /. float_of_int (List.length kcal))))

let days_subline days =
  let logged_count = List.length (logged days) in
  let with_target =
    List.filter_map
      (fun (day : Ui_trends.day) ->
        match (day.calories_kcal, day.calorie_target_kcal) with
        | Some kcal, Some target -> Some (kcal <= target)
        | _ -> None)
      days
  in
  let logged_line =
    Printf.sprintf "%d of %d days logged" logged_count (List.length days)
  in
  match with_target with
  | [] -> logged_line
  | met ->
      logged_line ^ separator
      ^ Printf.sprintf "%d at or under target"
          (List.length (List.filter Fun.id met))

let latest weights =
  List.fold_left (fun _ weigh_in -> Some weigh_in) None weights

let weights_headline weights =
  match latest weights with
  | Some (weigh_in : Ui_trends.weigh_in) -> Ui_format.kg weigh_in.weight_kg
  | None -> "No weigh-ins"

let weights_subline weights =
  match (weights, latest weights) with
  | [ _ ], _ -> "1 weigh-in"
  | (first : Ui_trends.weigh_in) :: _, Some last ->
      Printf.sprintf "%s across %d weigh-ins"
        (Ui_format.signed_kg (last.weight_kg -. first.weight_kg))
        (List.length weights)
  | _ -> "No weigh-ins"

let source_label = function
  | "withings" -> "Withings"
  | "manual" -> "Manual"
  | source -> String.capitalize_ascii source

let deleted_weigh_in_context (weigh_in : Ui_trends.weigh_in) =
  Printf.sprintf "The user deleted weigh-in %s (%s)." weigh_in.id
    (Ui_format.kg weigh_in.weight_kg)

let plot_width = 600.

type bar = {
  x : float;
  y : float;
  width : float;
  height : float;
  over_target : bool;
}

type tick = { x1 : float; x2 : float; y : float }

type calorie_chart = {
  height : float;
  top_kcal : int;
  bars : bar list;
  targets : tick list;
}

(* The highest day or target with 5% headroom, rounded up to 500 kcal. *)
let top_kcal days =
  let highest =
    List.fold_left
      (fun highest (day : Ui_trends.day) ->
        List.fold_left max highest
          (List.filter_map Fun.id
             [ day.calories_kcal; day.calorie_target_kcal ]))
      0 days
  in
  let step = 500. in
  max 500
    (Float.to_int (Float.ceil (float_of_int highest *. 1.05 /. step) *. step))

let calorie_chart days =
  match logged days with
  | [] -> None
  | _ ->
      let height = 120. and top_kcal = top_kcal days in
      let slot = plot_width /. float_of_int (List.length days) in
      let y kcal =
        height -. (float_of_int kcal /. float_of_int top_kcal *. height)
      in
      let bars =
        List.concat
          (List.mapi
             (fun i (day : Ui_trends.day) ->
               match day.calories_kcal with
               | None -> []
               | Some kcal ->
                   [
                     {
                       x = (float_of_int i +. 0.2) *. slot;
                       y = y kcal;
                       width = 0.6 *. slot;
                       height = height -. y kcal;
                       over_target =
                         (match day.calorie_target_kcal with
                         | Some target -> kcal > target
                         | None -> false);
                     };
                   ])
             days)
      and targets =
        List.concat
          (List.mapi
             (fun i (day : Ui_trends.day) ->
               match day.calorie_target_kcal with
               | None -> []
               | Some target ->
                   [
                     {
                       x1 = (float_of_int i +. 0.1) *. slot;
                       x2 = (float_of_int i +. 0.9) *. slot;
                       y = y target;
                     };
                   ])
             days)
      in
      Some { height; top_kcal; bars; targets }

type weight_chart = {
  height : float;
  low_kg : float;
  high_kg : float;
  points : (float * float) list;
}

let weight_height = 96.

(* Weights are continuous: the line joins the readings there are. *)
let weight_chart ~x readings =
  match Ui_chart.domain (List.map snd readings) with
  | None -> None
  | Some ((low_kg, high_kg) as domain) ->
      let y = Ui_chart.scale ~domain ~range:(weight_height, 0.) in
      Some
        {
          height = weight_height;
          low_kg;
          high_kg;
          points =
            List.map
              (fun (at, kg) -> (Ui_chart.apply x at, Ui_chart.apply y kg))
              readings;
        }

let day_weight_chart days =
  let readings =
    List.concat
      (List.mapi
         (fun i (day : Ui_trends.day) ->
           match day.mean_weight_kg with
           | Some kg -> [ (float_of_int i +. 0.5, kg) ]
           | None -> [])
         days)
  in
  weight_chart
    ~x:
      (Ui_chart.scale
         ~domain:(0., float_of_int (List.length days))
         ~range:(0., plot_width))
    readings

let weigh_in_chart weights =
  match (weights, latest weights) with
  | (first : Ui_trends.weigh_in) :: _, Some last ->
      let inset = 8. in
      weight_chart
        ~x:
          (Ui_chart.scale
             ~domain:(first.measured_at, last.measured_at)
             ~range:(inset, plot_width -. inset))
        (List.map
           (fun (w : Ui_trends.weigh_in) -> (w.measured_at, w.weight_kg))
           weights)
  | _ -> None

let point (x, y) = Printf.sprintf "%g %g" x y

let line_path = function
  | [] -> ""
  | first :: rest ->
      String.concat ""
        (("M" ^ point first) :: List.map (fun p -> "L" ^ point p) rest)

let dot_path points =
  String.concat "" (List.map (fun p -> "M" ^ point p ^ "h0") points)

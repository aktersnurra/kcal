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

let mean values =
  float_of_int (List.fold_left ( + ) 0 values)
  /. float_of_int (List.length values)

let average_kcal days =
  match logged days with
  | [] -> None
  | kcal -> Some (Ui_format.thousands (Float.to_int (Float.round (mean kcal))))

type gap = { kcal : string; over : bool }

let target_gap days =
  let gaps =
    List.filter_map
      (fun (day : Ui_trends.day) ->
        match (day.calories_kcal, day.calorie_target_kcal) with
        | Some kcal, Some target -> Some (kcal - target)
        | _ -> None)
      days
  in
  match gaps with
  | [] -> None
  | gaps ->
      let gap = Float.to_int (Float.round (mean gaps)) in
      Some { kcal = Ui_format.thousands (abs gap); over = gap > 0 }

type bar = {
  x : float;
  width : float;
  track_top : float option;
  fill_top : float option;
  over_target : bool;
}

type calorie_chart = {
  height : float;
  top_kcal : int;
  gridlines : (int * float) list;
  bars : bar list;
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

let slot days = Ui_chart.plot_width /. float_of_int (List.length days)
let centre days i = (float_of_int i +. 0.5) *. slot days

let calorie_chart days =
  match logged days with
  | [] -> None
  | _ ->
      let height = 120. and top_kcal = top_kcal days in
      let slot = slot days in
      let width = Float.min 48. (0.6 *. slot) in
      let y kcal =
        height -. (float_of_int kcal /. float_of_int top_kcal *. height)
      in
      let step = if top_kcal > 1000 then 1000 else 500 in
      let gridlines =
        List.init (top_kcal / step) (fun i ->
            (top_kcal / step * step) - (i * step))
        |> List.filter (fun kcal -> kcal > 0)
        |> List.map (fun kcal -> (kcal, y kcal))
      in
      let marks =
        List.mapi
          (fun i (day : Ui_trends.day) ->
            let x = centre days i -. (width /. 2.) in
            let over_target =
              match (day.calories_kcal, day.calorie_target_kcal) with
              | Some kcal, Some target -> kcal > target
              | _ -> false
            in
            match (day.calories_kcal, day.calorie_target_kcal) with
            | None, None -> None
            | kcal, target ->
                Some
                  {
                    x;
                    width;
                    track_top = Option.map y target;
                    fill_top =
                      Option.map
                        (fun kcal ->
                          match target with
                          (* An overflow too thin to see would read as a
                             glitch. *)
                          | Some target when over_target ->
                              Float.min (y kcal) (y target -. 3.)
                          | _ -> y kcal)
                        kcal;
                    over_target;
                  })
          days
      in
      Some { height; top_kcal; gridlines; bars = List.filter_map Fun.id marks }

let weekdays = [| "M"; "T"; "W"; "T"; "F"; "S"; "S" |]

(* 1970-01-01 was a Thursday. *)
let weekday date =
  Option.map
    (fun seconds ->
      let days = Float.to_int (Float.floor (seconds /. 86400.)) in
      weekdays.((((days + 3) mod 7) + 7) mod 7))
    (Ui_time.of_rfc3339 (date ^ "T00:00:00Z"))

let axis_labels days =
  let count = List.length days in
  if count <= 7 then
    List.mapi
      (fun i (day : Ui_trends.day) ->
        ( centre days i,
          Option.value (weekday day.date) ~default:"",
          day.calories_kcal <> None ))
      days
  else
    List.filter_map
      (fun i ->
        Option.map
          (fun (day : Ui_trends.day) ->
            (centre days i, date_label day.date, day.calories_kcal <> None))
          (List.nth_opt days i))
      (List.sort_uniq compare [ 0; count / 2; count - 1 ])

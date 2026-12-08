type hero = { figure : string; unit_ : string; flag : string option }

let hero (intake : Ui_today.intake) =
  match (intake.remaining_kcal, intake.calories_kcal) with
  | Some remaining, _ when remaining < 0 ->
      {
        figure = Ui_format.thousands (-remaining);
        unit_ = "kcal";
        flag = Some "over";
      }
  | Some remaining, _ ->
      {
        figure = Ui_format.thousands remaining;
        unit_ = "kcal left";
        flag = None;
      }
  | None, eaten ->
      {
        figure = Ui_format.thousands (Option.value eaten ~default:0);
        unit_ = "kcal eaten";
        flag = None;
      }

let intake_aside (intake : Ui_today.intake) =
  Option.map
    (fun target ->
      Printf.sprintf "%s of %s eaten"
        (Ui_format.thousands (Option.value intake.calories_kcal ~default:0))
        (Ui_format.thousands target))
    intake.calorie_target_kcal

let protein_text ~eaten ~target =
  Printf.sprintf "%.0f / %.0f g" (Float.round eaten) (Float.round target)

type window_row = {
  label : string;
  value : string;
  elapsed : float;
  from_ : string;
  until : string;
  is_open : bool;
}

let minutes clock =
  Scanf.sscanf_opt clock "%d:%d" (fun hours minutes -> (hours * 60) + minutes)
  |> Option.value ~default:0

let window_row ~now (window : Ui_today.eating_window) =
  let day = 86_400. in
  let open_seconds =
    let length =
      (minutes window.closes - minutes window.opens + 1440) mod 1440
    in
    float_of_int (if length = 0 then 1440 else length) *. 60.
  in
  let fast_seconds = day -. open_seconds in
  (* A context older than the clock: roll the phase on to the present. *)
  let rec settle status =
    match status with
    | Ui_today.Open_until until when until <= now ->
        settle (Ui_today.Closed_until (until +. fast_seconds))
    | Closed_until until when until <= now ->
        settle (Open_until (until +. open_seconds))
    | status -> status
  in
  let share ~left ~length =
    Float.min 1. (Float.max 0. (1. -. (left /. length)))
  in
  match settle window.status with
  | Open_until until ->
      {
        label = "Window closes " ^ window.closes;
        value = Ui_time.countdown ~now ~until;
        elapsed = share ~left:(until -. now) ~length:open_seconds;
        from_ = window.opens;
        until = window.closes;
        is_open = true;
      }
  | Closed_until until ->
      {
        label = "Fasting until " ^ window.opens;
        value = Ui_time.countdown ~now ~until;
        elapsed = share ~left:(until -. now) ~length:fast_seconds;
        from_ = window.closes;
        until = window.opens;
        is_open = false;
      }

(* Days from 1970-01-01 to a proleptic Gregorian date (Howard Hinnant's
   days_from_civil). *)
let days_from_civil ~year ~month ~day =
  let year = if month <= 2 then year - 1 else year in
  let era = (if year >= 0 then year else year - 399) / 400 in
  let year_of_era = year - (era * 400) in
  let day_of_year =
    (((153 * (month + if month > 2 then -3 else 9)) + 2) / 5) + day - 1
  in
  let day_of_era =
    (year_of_era * 365) + (year_of_era / 4) - (year_of_era / 100) + day_of_year
  in
  (era * 146097) + day_of_era - 719468

let days_in_month ~year ~month =
  match month with
  | 2 ->
      if (year mod 4 = 0 && year mod 100 <> 0) || year mod 400 = 0 then 29
      else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

let digits text ~at ~length =
  if at + length > String.length text then None
  else
    let rec go index acc =
      if index = at + length then Some acc
      else
        match text.[index] with
        | '0' .. '9' as c -> go (index + 1) ((acc * 10) + Char.code c - 48)
        | _ -> None
    in
    go at 0

let char_at text index expected =
  index < String.length text && Char.equal text.[index] expected

let of_rfc3339 text =
  let ( let* ) = Option.bind in
  let* year = digits text ~at:0 ~length:4 in
  let* month = digits text ~at:5 ~length:2 in
  let* day = digits text ~at:8 ~length:2 in
  let* hour = digits text ~at:11 ~length:2 in
  let* minute = digits text ~at:14 ~length:2 in
  let* second = digits text ~at:17 ~length:2 in
  let separators =
    char_at text 4 '-' && char_at text 7 '-'
    && (char_at text 10 'T' || char_at text 10 't')
    && char_at text 13 ':' && char_at text 16 ':'
  in
  let in_range =
    month >= 1 && month <= 12 && day >= 1
    && day <= days_in_month ~year ~month
    && hour <= 23 && minute <= 59 && second <= 60
  in
  if not (separators && in_range) then None
  else
    (* Optional fraction, then the zone. *)
    let rec fraction_end index =
      if
        index < String.length text && text.[index] >= '0' && text.[index] <= '9'
      then fraction_end (index + 1)
      else index
    in
    let zone_at, fraction =
      if char_at text 19 '.' then
        let stop = fraction_end 20 in
        if stop = 20 then (-1, 0.)
        else (stop, float_of_string ("0." ^ String.sub text 20 (stop - 20)))
      else (19, 0.)
    in
    let* offset =
      if zone_at < 0 then None
      else if
        String.length text = zone_at + 1
        && (char_at text zone_at 'Z' || char_at text zone_at 'z')
      then Some 0
      else if
        String.length text = zone_at + 6
        && (char_at text zone_at '+' || char_at text zone_at '-')
        && char_at text (zone_at + 3) ':'
      then
        let* hours = digits text ~at:(zone_at + 1) ~length:2 in
        let* minutes = digits text ~at:(zone_at + 4) ~length:2 in
        let magnitude = (hours * 3600) + (minutes * 60) in
        Some (if char_at text zone_at '-' then -magnitude else magnitude)
      else None
    in
    let days = days_from_civil ~year ~month ~day in
    let seconds =
      (days * 86400) + (hour * 3600) + (minute * 60) + second - offset
    in
    Some (float_of_int seconds +. fraction)

let countdown ~now ~until =
  let seconds = until -. now in
  if seconds <= 0. then "now"
  else if seconds < 60. then "under a minute"
  else
    let minutes = int_of_float (seconds /. 60.) in
    let hours = minutes / 60 and minutes = minutes mod 60 in
    if hours = 0 then Printf.sprintf "%d min" minutes
    else if minutes = 0 then Printf.sprintf "%d h" hours
    else Printf.sprintf "%d h %d min" hours minutes

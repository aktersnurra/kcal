let kcal value = string_of_int value ^ " kcal"

(* Tenths, rounded half away from zero, as an integer; so 0.05 never prints
   as 0.0 because of binary noise. *)
let tenths value = Float.to_int (Float.round (value *. 10.))

let one_decimal tenths =
  let sign = if tenths < 0 then "-" else "" in
  let tenths = abs tenths in
  Printf.sprintf "%s%d.%d" sign (tenths / 10) (tenths mod 10)

let grams value =
  let tenths = tenths value in
  if tenths mod 10 = 0 then string_of_int (tenths / 10) ^ " g"
  else one_decimal tenths ^ " g"

let kg value = one_decimal (tenths value) ^ " kg"

let signed_kg value =
  let tenths = tenths value in
  if tenths > 0 then "+" ^ one_decimal tenths ^ " kg"
  else if tenths < 0 then "\u{2212}" ^ one_decimal (-tenths) ^ " kg"
  else "0.0 kg"

let sentence text =
  match text.[String.length text - 1] with
  | '.' | '!' | '?' -> text
  | _ -> text ^ "."
  | exception Invalid_argument _ -> text

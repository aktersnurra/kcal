let kcal value = string_of_int value ^ " kcal"

(* Groups of three split by a narrow no-break space, as in "1 100". *)
let thousands value =
  let rec groups n =
    if n < 1000 then string_of_int n
    else groups (n / 1000) ^ Printf.sprintf "\u{202f}%03d" (n mod 1000)
  in
  (if value < 0 then "-" else "") ^ groups (abs value)

(* Tenths, rounded half away from zero, as an integer; so 0.05 never prints
   as 0.0 because of binary noise. *)
let tenths value = Float.to_int (Float.round (value *. 10.))

let of_tenths tenths =
  let sign = if tenths < 0 then "-" else "" in
  let tenths = abs tenths in
  Printf.sprintf "%s%d.%d" sign (tenths / 10) (tenths mod 10)

let one_decimal value = of_tenths (tenths value)

let grams value =
  let tenths = tenths value in
  if tenths mod 10 = 0 then string_of_int (tenths / 10) ^ " g"
  else of_tenths tenths ^ " g"

let kg value = of_tenths (tenths value) ^ " kg"

let signed_kg value =
  let tenths = tenths value in
  if tenths > 0 then "+" ^ of_tenths tenths ^ " kg"
  else if tenths < 0 then "\u{2212}" ^ of_tenths (-tenths) ^ " kg"
  else "0.0 kg"

let sentence text =
  match text.[String.length text - 1] with
  | '.' | '!' | '?' -> text
  | _ -> text ^ "."
  | exception Invalid_argument _ -> text

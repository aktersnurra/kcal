(* The path is kept innermost-first while an error travels outwards, so each
   enclosing field prepends its own name. *)
type error = { path : string list; expected : string }

let error_to_string { path; expected } =
  let path =
    List.fold_left
      (fun text segment ->
        if String.length segment > 0 && segment.[0] = '[' then text ^ segment
        else if String.equal text "" then segment
        else text ^ "." ^ segment)
      "" path
  in
  if String.equal path "" then "expected " ^ expected
  else path ^ ": expected " ^ expected

type 'a t = Yojson.Safe.t -> ('a, error) result

let fail expected = Error { path = []; expected }
let ( let* ) = Result.bind

let within segment =
  Result.map_error (fun e -> { e with path = segment :: e.path })

let int = function `Int value -> Ok value | _ -> fail "an integer"

let number = function
  | `Int value -> Ok (float_of_int value)
  | `Float value -> Ok value
  | _ -> fail "a number"

let string = function `String value -> Ok value | _ -> fail "a string"
let bool = function `Bool value -> Ok value | _ -> fail "a boolean"

let timestamp = function
  | `String text -> (
      match Ui_time.of_rfc3339 text with
      | Some seconds -> Ok seconds
      | None -> fail "an RFC 3339 timestamp")
  | _ -> fail "an RFC 3339 timestamp"

let nullable decode = function
  | `Null -> Ok None
  | json -> (
      match decode json with
      | Ok value -> Ok (Some value)
      | Error error ->
          Error { error with expected = error.expected ^ " or null" })

let list decode = function
  | `List values ->
      let rec go index acc = function
        | [] -> Ok (List.rev acc)
        | value :: rest ->
            let* decoded =
              within ("[" ^ string_of_int index ^ "]") (decode value)
            in
            go (index + 1) (decoded :: acc) rest
      in
      go 0 [] values
  | _ -> fail "a list"

let field_opt name decode = function
  | `Assoc fields -> (
      match List.assoc_opt name fields with
      | None -> Ok None
      | Some value -> within name (Result.map Option.some (decode value)))
  | _ -> fail "an object"

let field name decode json =
  let* value = field_opt name decode json in
  match value with
  | Some value -> Ok value
  | None -> Error { path = [ name ]; expected = "a field" }

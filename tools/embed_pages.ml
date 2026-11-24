(* embed_pages SHELL (NAME SCRIPT)...: prints an OCaml module with one string
   per page, the shell with its {{script}} marker replaced by the script
   inlined. embed_pages --html SHELL SCRIPT prints one such page as HTML. *)

let read path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let marker = "{{script}}"

let find ~needle haystack =
  let needle_length = String.length needle in
  let rec go from =
    if from + needle_length > String.length haystack then None
    else if String.equal (String.sub haystack from needle_length) needle then
      Some from
    else go (from + 1)
  in
  go 0

(* An inline script ends at the first "</script" in any case, and "<!--"
   changes how the HTML parser reads the rest of it. In JavaScript string and
   regex literals, "<\/" and "<\!" mean the same characters. *)
let escape_inline_script script =
  let buffer = Buffer.create (String.length script) in
  let length = String.length script in
  let rec go index =
    if index < length then
      if
        index + 8 <= length
        && String.equal
             (String.lowercase_ascii (String.sub script index 8))
             "</script"
      then (
        Buffer.add_string buffer "<\\/";
        go (index + 2))
      else if
        index + 4 <= length && String.equal (String.sub script index 4) "<!--"
      then (
        Buffer.add_string buffer "<\\!";
        go (index + 2))
      else (
        Buffer.add_char buffer script.[index];
        go (index + 1))
  in
  go 0;
  Buffer.contents buffer

let page shell script =
  match find ~needle:marker shell with
  | None -> failwith ("shell has no " ^ marker ^ " marker")
  | Some at ->
      let rest = at + String.length marker in
      if
        Option.is_some
          (find ~needle:marker
             (String.sub shell rest (String.length shell - rest)))
      then failwith ("shell has more than one " ^ marker ^ " marker");
      String.sub shell 0 at ^ "<script>"
      ^ escape_inline_script script
      ^ "</script>"
      ^ String.sub shell rest (String.length shell - rest)

let () =
  match Array.to_list Sys.argv with
  | [ _; "--html"; shell; script ] ->
      (* One page as an HTML file, for the dev harness. *)
      print_string (page (read shell) (read script))
  | _ :: shell :: pages ->
      let shell = read shell in
      let rec emit = function
        | [] -> ()
        | name :: script :: rest ->
            Printf.printf "let %s = %S\n" name (page shell (read script));
            emit rest
        | [ name ] -> failwith ("page " ^ name ^ " has no script")
      in
      emit pages
  | _ ->
      failwith "usage: embed_pages SHELL (NAME SCRIPT)... | --html SHELL SCRIPT"

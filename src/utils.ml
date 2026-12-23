module String =
  struct
    include String

    let contains_string haystack needle =
      let nlen = length needle in
      let last_index = length haystack - nlen in
      let rec aux hi ni =
        if ni = nlen
        then true
        else if haystack.[hi] <> needle.[ni]
        then false
        else aux (hi + 1) (ni + 1)
      in
      let rec loop i =
        if i > last_index
        then false
        else if aux i 0
        then true
        else loop (i + 1)
      in
      loop 0
  end

let to_pascal_case str =
  String.split_on_char '_' str
  |> List.tl (* Drop GL prefix. *)
  |> List.map (function
         | "1D" | "2D" | "3D" as str -> str
         | str -> String.(capitalize_ascii (lowercase_ascii str)))
  |> String.concat ""

let replace_if_reserved_caml_word = function
  | "type" -> "kind"
  | "end" -> "finish"
  | "val" -> "value"
  | s -> s

let replace_if_reserved_c_word = function
  | "value" -> "ml_value" (* not a reserved word, but collides with the type name of OCaml values. *)
  | s -> s

let remove_gl_prefix str =
  String.(uncapitalize_ascii (sub str 2 (length str - 2)))

let output_file out_channel filename =
  let in_channel = open_in filename in
  output_string out_channel (really_input_string in_channel (in_channel_length in_channel));
  close_in_noerr in_channel

let output_width =
  match Option.bind (Sys.getenv_opt "COLUMNS") int_of_string_opt with
  | Some n when n >= 40 -> n
  | None when Unix.isatty Unix.stderr -> 132
  | _ -> max_int

let warn_at ?fail filename line fmt =
  Printf.ksprintf (fun s ->
      let prefix =
        if line <> 0
        then Printf.sprintf "%s:%5d:  " filename line
        else Printf.sprintf "%s:%5s:  " filename ""
      in
      let prefix_len = String.length prefix in
      if prefix_len + String.length s <= output_width then
        Printf.eprintf "%s%s\n%!" prefix s
      else (
        let open Buffer in
        let buffer = create output_width in
        let indent = String.make prefix_len ' ' in
        let words = String.split_on_char ' ' s in
        add_string buffer prefix;
        add_string buffer (List.hd words);
        List.iter (fun word ->
            let buffer_length = length buffer in
            if buffer_length + 1 + String.length word <= output_width then (
              add_char buffer ' '
            ) else (
              Printf.eprintf "%s\n" (contents buffer);
              clear buffer;
              add_string buffer indent
            );
            add_string buffer word
          ) (List.tl words);
        Printf.eprintf "%s\n%!" (contents buffer)
      );
      if fail <> None then failwith s
    ) fmt

let warn ?fail filename (line, _col) fmt = warn_at ?fail filename line fmt

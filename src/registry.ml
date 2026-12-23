open Utils

type enum = {
    ename: string;
    value: string;
    groups: string list;
    value_group: string option;
    value_type: string option;
    value_length: string option;
    line: int;
  }

type caml_type =
  | Unit
  | Int
  | Bool
  | Float
  | String
  | Int64
  | Type of string
  | Enum of string
  | List of caml_type
  | Array of caml_type
  | Bigarray of string * string
  | Unimplemented

type param = {
    pname: string;
    gl_type: string;
    caml_type: caml_type;
    length: string option;
    value_for: string option;
    line: int;
  }

let caml_type_of_param gl_type gl_group gl_class length value_for =
  let has_value_for = value_for <> None in
  match gl_type with
  | _ when gl_class = Some "pointer" -> Type "pointer"
  | _ when gl_class <> None && String.ends_with ~suffix:"*" gl_type && length <> Some "1" -> Array (Type (Option.get gl_class))
  | _ when gl_class <> None -> Type (Option.get gl_class)
  | "void" -> Unit
  | "GLenum" | "GLint" when gl_group <> None -> Enum (Option.get gl_group)
  | "GLenum *" | "GLint *" when gl_group <> None && length = Some "1" -> Enum (Option.get gl_group)
  | "GLenum *" | "const GLenum *" when gl_group <> None -> Array (Enum (Option.get gl_group))
  | "GLboolean" -> Bool
  | "GLboolean *" when length = Some "1" -> Bool
  | "GLboolean *" -> Array Bool
  | "GLchar *" | "const GLchar *" | "const GLubyte *" -> String
  | "const GLchar *const*" -> Array (Bigarray ("char", "int8_unsigned_elt"))
  | "GLfloat" | "GLdouble" -> Float
  | "GLfloat *" when length = Some "1" -> Float
  | "GLfloat *" -> Array Float
  | "const GLfloat *" when has_value_for -> Array Float
  | "const GLfloat *" -> Bigarray ("float", "float32_elt")
  | "GLint" | "GLuint" | "GLsizei" | "GLintptr" | "GLsizeiptr" -> Int
  | "GLint64" | "GLuint64" -> Int64
  | "GLint *" | "GLuint *" | "GLsizei *" when length = Some "1" -> Int
  | "GLint *" | "GLuint *" | "GLsizei *" -> Array Int
  | "GLint64 *" | "GLuint64 *" when length = Some "1" -> Int64
  | "GLint64 *" | "GLuint64 *" -> Array Int64
  | "const GLint *" | "const GLuint *" when has_value_for -> Array Int
  | "const GLint *" | "const GLuint *" -> Bigarray ("int32", "int32_elt")
  | "const GLint64 *" | "const GLuint64 *" when has_value_for -> Array Int64
  | "const GLint64 *" | "const GLuint64 *" -> Bigarray ("int64", "int64_elt")
  | "const GLsizei *" when has_value_for -> Array Int
  | "const GLsizei *" -> Bigarray ("nativeint", "nativeint_elt")
  | "const void *" -> Bigarray ("'typ", "'kind")
  | "GLbitfield" when gl_group <> None -> List (Enum (Option.get gl_group))
  | "GLbitfield" -> List Int
  | _ -> Unimplemented

let null_param : param = Obj.magic 0

type command = {
    proto: param;
    params: param list;
    alias: string;
    line: int;
  }

type api = GL_API | GLES1_API | GLES2_API | GLSC2_API

let api_of_string = function
  | "gl" -> GL_API
  | "gles1" -> GLES1_API
  | "gles2" -> GLES2_API
  | "glsc2" -> GLSC2_API
  | _ -> failwith "api_of_string"

let string_of_api = function
  | GL_API -> "GL"
  | GLES1_API -> "GLES1"
  | GLES2_API -> "GLES2"
  | GLSC2_API -> "GLSC2"

type profile = Common | Core | Compatibility

let string_of_profile = function
  | Common -> "common"
  | Core -> "core"
  | Compatibility -> "compatibility"

type feature_list = {
    api: api;
    version: string;
    profile: profile;
    required_enums: (string * int) list;
    required_commands: (string * int) list;
    removed_enums: (string * int) list;
    removed_commands: (string * int) list;
  }

let rec attrs_assoc key = function
  | [] -> raise Not_found
  | ((_, name), value) :: _ when name = key -> value
  | _ :: tl -> attrs_assoc key tl

let rec attrs_assoc_opt key = function
  | [] -> None
  | ((_, name), value) :: _ when name = key -> Some value
  | _ :: tl -> attrs_assoc_opt key tl

let propagate_groups_by_value enums =
  let enums =
    List.map (fun enum -> int_of_string enum.value, enum) enums
    |> List.sort (fun e1 e2 -> fst e1 - fst e2)
    |> List.map snd
  in
  let rec aux acc staged value groups = function
    | [] ->
       List.fold_left (fun acc enum ->
           (if enum.groups = groups then enum else {enum with groups}) :: acc
         ) acc staged
    | hd :: tl when hd.value = value ->
       let groups =
         List.fold_left (fun groups g ->
             if List.mem g groups then groups else g :: groups
           ) groups hd.groups
       in
       aux acc (hd :: staged) value groups tl
    | hd :: tl ->
       let acc =
         List.fold_left (fun acc enum ->
             (if enum.groups = groups then enum else {enum with groups}) :: acc
           ) acc staged
       in
       aux acc [hd] hd.value hd.groups tl
  in
  aux [] [] "" [] enums

(* Shared parsing context, threaded through the parsing functions. *)
type parse_ctx = {
  xml_input: Xmlm.input;
  enums_by_name: (string, enum) Hashtbl.t;
  commands_by_name: (string, command) Hashtbl.t;
  features: feature_list list ref;
}

let warn xml_input fmt = Utils.warn "gl.xml" (Xmlm.pos xml_input) fmt
let warn_at line fmt = Utils.warn_at "gl.xml" line fmt

let rec drop ctx = match Xmlm.input ctx.xml_input with
  | `El_start _ -> drop ctx; drop ctx
  | `El_end -> ()
  | `Data _ | `Dtd _ -> drop ctx

let read_enum ctx attrs =
  let line = fst (Xmlm.pos ctx.xml_input) in
  drop ctx;
  try
    let ename = attrs_assoc "name" attrs in
    let value = attrs_assoc "value" attrs in
    let groups = Option.fold ~none:[] ~some:(String.split_on_char ',') (attrs_assoc_opt "group" attrs) in
    let value_group = attrs_assoc_opt "x_value_group" attrs in
    let value_type = attrs_assoc_opt "x_value_type" attrs in
    let value_length = attrs_assoc_opt "x_value_length" attrs in
    { ename; value; groups; value_group; value_type; value_length; line }
  with
  | Not_found ->
     warn_at line "Found enum with missing name or value (%s)"
       (String.concat ", " (List.map (fun ((_, name), value) -> Printf.sprintf "%s = \"%s\"" name value) attrs));
     raise Not_found

let read_param ctx attrs =
  let line = fst (Xmlm.pos ctx.xml_input) in
  let gl_group, gl_class = match attrs_assoc_opt "group" attrs, attrs_assoc_opt "class" attrs with
    (* Although the parameters expecting values from the {Shader,Program}BinaryFormat
       groups are of type GLenum, no enums are actually defined to be in these groups.
       Turning those two groups into classes has the effect of making related values be
       of an abstract type in the context of this binding and allows actually using them. *)
    | Some "ShaderBinaryFormat", None -> None, Some "shader_binary_format"
    | Some "ProgramBinaryFormat", None -> None, Some "program_binary_format"
    | g, c -> g, Option.map (String.map (function ' ' -> '_' | c -> c)) c
  in
  let gl_kind = attrs_assoc_opt "kind" attrs in
  let length = attrs_assoc_opt "len" attrs in
  let value_for = attrs_assoc_opt "x_value_for" attrs in
  let rec aux depth gl_type pname data_is_name = match Xmlm.input ctx.xml_input with
    | `El_start ((_, "name"), _) -> aux (depth + 1) gl_type pname true
    | `El_start ((_, "ptype"), _) -> aux (depth + 1) gl_type pname false
    | `El_start ((_, name), _) ->
       warn ctx.xml_input "Don’t know what to do with element %s at param scope." name;
       drop ctx; aux depth gl_type pname data_is_name
    | `El_end when depth > 1 -> aux (depth - 1) gl_type pname false
    | `El_end ->
       if gl_class <> None && not (Array.exists (String.contains_string gl_type) [|"GLuint"; "GLsync"; "GLenum"; "const void *"|]) then
         warn ctx.xml_input "Found parameter \"%s\" with non-empty class \"%s\" and unexpected type \"%s\"."
           pname (Option.get gl_class) gl_type;
       if Array.fold_left (fun c o -> if o = None then c else c + 1) 0 [|gl_group; gl_class; gl_kind|] > 1 then
         [ "group", gl_group; "class", gl_class; "kind", gl_kind ]
         |> List.filter_map (fun (n, o) -> Option.map (fun o -> Printf.sprintf "%s: \"%s\"" n o) o)
         |> String.concat ", "
         |> warn ctx.xml_input "Found parameter \"%s\" with more than one attribute among group, class or kind (%s)." pname;
       let caml_type = caml_type_of_param gl_type gl_group gl_class length value_for in
       { pname; gl_type; caml_type; length; value_for; line }
    | `Data str when data_is_name && pname = "" -> aux depth gl_type str true
    | `Data str when data_is_name ->
       warn ctx.xml_input "Found parameter with several names (current: \"%s\", new: \"%s\"); keeping current name." pname str;
       aux depth gl_type pname data_is_name
    | `Data str when gl_type = "" -> aux depth str pname false
    | `Data str -> aux depth (Printf.sprintf "%s %s" gl_type str) pname false
    | `Dtd _ -> aux depth gl_type pname data_is_name
  in
  aux 1 "" "" false

let enums_scope ctx propagate_groups =
  let rec aux acc = match Xmlm.input ctx.xml_input with
    | `El_start ((_, "unused"), _) -> drop ctx; aux acc
    | `El_start ((_, "enum"), attrs) -> begin
        try aux (read_enum ctx attrs :: acc)
        with Not_found -> aux acc
      end
    | `El_start ((_, name), _) ->
       warn ctx.xml_input "Don’t know what to do with element %s at enums scope." name;
       drop ctx; aux acc
    | `El_end ->
       List.iter (fun enum ->
           match Hashtbl.find_opt ctx.enums_by_name enum.ename with
           | None -> Hashtbl.add ctx.enums_by_name enum.ename enum
           | Some current ->
              warn_at enum.line "Found duplicated enum \"%s\" (current value: \"%s\", new value: \"%s\"); keeping current value."
                enum.ename current.value enum.value
         ) (if propagate_groups then propagate_groups_by_value acc else acc)
    | `Data _ ->
       warn ctx.xml_input "Don’t know what to do with data at enums scope.";
       aux acc
    | `Dtd _ -> aux acc
  in
  aux []

let command_scope ctx =
  let rec aux proto params alias = match Xmlm.input ctx.xml_input with
    | `El_start ((_, "glx"), _)
    | `El_start ((_, "vecequiv"), _) -> drop ctx; aux proto params alias
    | `El_start ((_, "alias"), attrs) when alias <> "" ->
       warn ctx.xml_input "Command %s aliases several commands (current alias: %s, new alias: %s); keeping current alias."
         proto.pname alias (attrs_assoc "name" attrs);
       drop ctx; aux proto params alias
    | `El_start ((_, "alias"), attrs) ->
       let alias = attrs_assoc "name" attrs in
       drop ctx; aux proto params alias
    | `El_start ((_, "param"), attrs) ->
       let param = read_param ctx attrs in
       aux proto (param :: params) alias
    | `El_start ((_, "proto"), _) when proto != null_param ->
       warn ctx.xml_input "Command %s declares several prototypes; keeping current prototype." proto.pname;
       drop ctx; aux proto params alias
    | `El_start ((_, "proto"), attrs) ->
       let proto = read_param ctx attrs in
       aux proto params alias
    | `El_start ((_, name), _) ->
       warn ctx.xml_input "Don’t know what to do with element %s at command scope." name;
       drop ctx; aux proto params alias
    | `El_end when proto == null_param ->
       warn ctx.xml_input "Found command without prototype."
    | `El_end when Hashtbl.mem ctx.commands_by_name proto.pname ->
       warn_at proto.line "Found duplicated command %s; keeping current command." proto.pname
    | `El_end -> Hashtbl.add ctx.commands_by_name proto.pname { proto; params = List.rev params; alias; line = proto.line }
    | `Data _ ->
       warn ctx.xml_input "Don’t know what to do with data at command scope.";
       aux proto params alias
    | `Dtd _ -> aux proto params alias
  in
  aux null_param [] ""

let rec commands_scope ctx = match Xmlm.input ctx.xml_input with
  | `El_start ((_, "command"), _) -> command_scope ctx; commands_scope ctx
  | `El_start ((_, name), _) ->
     warn ctx.xml_input "Don’t know what to do with element %s at commands scope." name;
     drop ctx; commands_scope ctx
  | `El_end -> ()
  | `Data _ ->
     warn ctx.xml_input "Don’t know what to do with data at commands scope.";
     commands_scope ctx
  | `Dtd _ -> commands_scope ctx

let feature_scope ctx attrs =
  let api = api_of_string (attrs_assoc "api" attrs) in
  let version = attrs_assoc "number" attrs in
  let rec aux1 depth enums commands = match Xmlm.input ctx.xml_input with
    | `El_start ((_, "type"), _) -> drop ctx; aux1 depth enums commands
    | `El_start ((_, "enum"), attrs) ->
       let line = fst (Xmlm.pos ctx.xml_input) in
       aux1 (depth + 1) ((attrs_assoc "name" attrs, line) :: enums) commands
    | `El_start ((_, "command"), attrs) ->
       let line = fst (Xmlm.pos ctx.xml_input) in
       aux1 (depth + 1) enums ((attrs_assoc "name" attrs, line) :: commands)
    | `El_start ((_, name), _) ->
       warn ctx.xml_input "Don’t know what to do with element %s at feature scope." name;
       drop ctx; aux1 depth enums commands
    | `El_end when depth > 1 -> aux1 (depth - 1) enums commands
    | `El_end -> enums, commands
    | `Data _ ->
       warn ctx.xml_input "Don’t know what to do with data at require/remove scope.";
       aux1 depth enums commands
    | `Dtd _ -> aux1 depth enums commands
  in
  let required_enums = Array.make 3 [] in
  let required_commands = Array.make 3 [] in
  let removed_enums = Array.make 3 [] in
  let removed_commands = Array.make 3 [] in
  let int_of_attrs_profile attrs = match attrs_assoc_opt "profile" attrs with
    | Some "core" -> 1
    | Some "compatibility" -> 2
    | _ -> 0
  in
  let profile_of_int = function
    | 0 -> Common
    | 1 -> Core
    | 2 -> Compatibility
    | _ -> failwith "profile_of_int"
  in
  let rec aux2 () = match Xmlm.input ctx.xml_input with
    | `El_start ((_, "require"), attrs) ->
       let i = int_of_attrs_profile attrs in
       let enums, commands = aux1 1 required_enums.(i) required_commands.(i) in
       required_enums.(i) <- enums;
       required_commands.(i) <- commands;
       aux2 ()
    | `El_start ((_, "remove"), attrs) ->
       let i = int_of_attrs_profile attrs in
       let enums, commands = aux1 1 removed_enums.(i) removed_commands.(i) in
       removed_enums.(i) <- enums;
       removed_commands.(i) <- commands;
       aux2 ()
    | `El_start ((_, name), _) ->
       warn ctx.xml_input "Don’t know what to do with element %s at feature scope." name;
       drop ctx; aux2 ()
    | `El_end ->
       for i = 0 to 2 do
         let required_enums = required_enums.(i) in
         let required_commands = required_commands.(i) in
         let removed_enums = removed_enums.(i) in
         let removed_commands = removed_commands.(i) in
         let profile = profile_of_int i in
         if required_enums <> [] || required_commands <> [] || removed_enums <> [] || removed_commands <> []
         then ctx.features := { api; version; profile; required_enums; required_commands; removed_enums; removed_commands } :: !(ctx.features)
       done
    | `Data _ ->
       warn ctx.xml_input "Don’t know what to do with data at feature scope.";
       aux2 ()
    | `Dtd _ -> aux2 ()
  in
  aux2 ()

let rec registry_scope ctx = match Xmlm.input ctx.xml_input with
  | `El_start ((_, "comment"), _)
  | `El_start ((_, "types"), _)
  | `El_start ((_, "kinds"), _)
  | `El_start ((_, "extensions"), _) -> drop ctx; registry_scope ctx
  | `El_start ((_, "commands"), _) -> commands_scope ctx; registry_scope ctx
  | `El_start ((_, "enums"), attrs) ->
     enums_scope ctx (attrs_assoc_opt "group" attrs <> Some "SpecialNumbers");
     registry_scope ctx
  | `El_start ((_, "feature"), attrs) -> feature_scope ctx attrs; registry_scope ctx
  | `El_start ((_, name), _) ->
     warn ctx.xml_input "Don’t know what to do with element %s at registry scope." name;
     drop ctx; registry_scope ctx
  | `El_end -> ()
  | `Data _ ->
     warn ctx.xml_input "Don’t know what to do with data at registry scope.";
     registry_scope ctx
  | `Dtd _ -> registry_scope ctx

let rec global_scope ctx =
  begin match Xmlm.input ctx.xml_input with
  | `El_start ((_, "registry"), _) -> registry_scope ctx
  | `El_start ((_, name), _) ->
     warn ctx.xml_input "Don’t know what to do with element %s at global scope." name;
     drop ctx
  | `El_end | `Data _ -> assert false
  | `Dtd _ -> ()
  end;
  if not (Xmlm.eoi ctx.xml_input) then global_scope ctx

let load filename =
  let opengl_registry_in = open_in filename in
  let xml_input = Xmlm.make_input ~strip:true (`Channel opengl_registry_in) in
  let ctx = {
    xml_input;
    enums_by_name = Hashtbl.create 4096;
    commands_by_name = Hashtbl.create 4096;
    features = ref [];
  } in
  global_scope ctx;
  close_in_noerr opengl_registry_in;
  ctx.enums_by_name, ctx.commands_by_name, List.rev !(ctx.features)

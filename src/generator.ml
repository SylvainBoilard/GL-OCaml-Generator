open Utils
open Registry
open Printf

let get_gl_include_file_name api version = match api, version with
  | GL_API, _ -> "GL/gl.h"
  | GLES1_API, ("1.0"|"1.1") -> "GLES/gl.h"
  | GLES2_API, "2.0" -> "GLES2/gl2.h"
  | GLES2_API, "3.0" -> "GLES3/gl3.h"
  | GLES2_API, "3.1" -> "GLES3/gl31.h"
  | GLES2_API, "3.2" -> "GLES3/gl32.h"
  | _ -> failwith "get_gl_include_file_name"

let is_caml_type_block = function
  | Type "pointer" -> true
  | Unit | Int | Bool | Type _ | Enum _ | Unimplemented -> false
  | _ -> true

let rec string_of_caml_type = function
  | Unit -> "unit"
  | Int -> "int"
  | Bool -> "bool"
  | Float -> "float"
  | String -> "string"
  | Int64 -> "int64"
  | Type "pointer" -> "('typ, 'kind) pointer"
  | Type gl_class -> gl_class
  | Enum gl_group -> sprintf "[`%s] enum" gl_group
  | List ml_type -> string_of_caml_type ml_type ^ " list"
  | Array ml_type -> string_of_caml_type ml_type ^ " array"
  | Bigarray (t, elt) -> sprintf "(%s, %s, c_layout) Genarray.t" t elt
  | Unimplemented -> "'unkn"

let c_value_of_caml_value value = function
  | Unit -> failwith "c_value_of_caml_value: unit value"
  | Type "pointer" -> sprintf "Pointer_val(%s)" value
  | Type "sync" -> sprintf "Cptr_val(GLsync, %s)" value
  | Int | Type _ -> sprintf "Int_val(%s)" value
  | Bool -> sprintf "Bool_val(%s)" value
  | Float -> sprintf "Double_val(%s)" value
  | String -> sprintf "String_val(%s)" value
  | Int64 -> sprintf "Int64_val(%s)" value
  | Enum _ -> sprintf "gl_enums[Int_val(%s)]" value
  | List _ -> sprintf "caml_convert_flag_list(%s, gl_enums)" value
  | Array _ -> sprintf "%s_array" value
  | Bigarray _ -> sprintf "Caml_ba_data_val(%s)" value
  | Unimplemented -> failwith "c_value_of_caml_value: unimplemented value"

let caml_value_of_c_value value = function
  | Unit -> failwith "caml_value_of_c_value: unit value"
  | Type "pointer" -> failwith "caml_value_of_c_value: pointer value"
  | Type "sync" -> sprintf "Val_cptr(%s)" value
  | Int | Type _ -> sprintf "Val_int(%s)" value
  | Bool -> sprintf "Val_bool(%s)" value
  | Float -> sprintf "caml_copy_double(%s)" value
  | String -> sprintf "caml_copy_string(%s)" value
  | Int64 -> sprintf "caml_copy_int64(%s)" value
  | Enum _ -> sprintf "Val_int(FIND_VALUE_OFFSET(gl_enums, %s))" value
  | List _ -> failwith "caml_value_of_c_value: list value"
  | Array _ -> sprintf "caml_%s_array" value
  | Bigarray _ -> failwith "caml_value_of_c_value: bigarray value"
  | Unimplemented -> failwith "caml_value_of_c_value: unimplemented value"

(* Variants whose C output type is fixed (float, bool, int64) are not
   polymorphic: the payload type of their "value_for" selector and their
   output type are the concrete type, so only enums carrying a matching
   payload are accepted.  Only int outputs remain polymorphic ('a). *)
let monomorphic_payload = function
  | Float | Array Float -> Some "float"
  | Bool | Array Bool -> Some "bool"
  | Int64 | Array Int64 -> Some "int64"
  | _ -> None

(* Plain (non-selector) parameter of a propagated payload group: the
   parameter type carries a phantom payload so that enums carrying one
   still typecheck.  The C stub is unchanged: enum constructors remain
   immediate integers at runtime, the payload exists only at type level.
   Each such parameter gets its own fresh type variable (from
   fresh_type_var): sharing the "value_for" variable 'a would wrongly
   unify the phantom payload with the selector payload in commands that
   take both kinds of parameters.  ('_ would be ideal but OCaml rejects
   it in external declarations.) *)
let propagated_param_type payload_groups fresh_type_var caml_type =
  match caml_type with
  | Enum g | Array (Enum g) | List (Enum g) when List.mem g payload_groups ->
     let type_var = fresh_type_var () in
     (match caml_type with
      | Enum g -> Some (sprintf "([`%s] * %s) enum" g type_var)
      | Array (Enum g) -> Some (sprintf "([`%s] * %s) enum array" g type_var)
      | List (Enum g) -> Some (sprintf "([`%s] * %s) enum list" g type_var)
      | _ -> None)
  | _ -> None

(* Returns the C expression giving the length of an array parameter, together
   with its C type, so that loop counters can use the same type as the
   (implicit) input storing the size. *)
let get_length param exp_in_params imp_in_params = match param.length with
  | None -> failwith "get_length: parameter has no length"
  | Some length ->
     (* When the length is a COMPSIZE(...) expression and the parameter has a
        "value_for" attribute, the length depends on the runtime value of the
        selector: look it up in the gl_enums_value_length table (parallel to
        gl_enums, so the OCaml enum value is directly the index) instead of
        emitting the unimplementable COMPSIZE literal. *)
     begin match param.value_for with
     | Some ref_pname when String.starts_with ~prefix:"COMPSIZE(" length ->
        let ref_param =
          match List.find_opt (fun p -> p.pname = ref_pname) (exp_in_params @ imp_in_params) with
          | Some p -> p
          | None -> failwith (sprintf "get_length: \"value_for\" selector \"%s\" not found" ref_pname)
        in
        (sprintf "value_length_of_selector(%s)" (replace_if_reserved_c_word ref_param.pname), "GLsizei")
     | _ ->
        match List.find_opt (fun other_param -> other_param.pname = length) exp_in_params with
        | Some other_param ->
           let other_pname = replace_if_reserved_c_word other_param.pname in
           (c_value_of_caml_value other_pname other_param.caml_type, "int")
        | None ->
           (match List.find_opt (fun other_param -> other_param.pname = length) imp_in_params with
            | Some other_param -> (replace_if_reserved_c_word length, other_param.gl_type)
            | None -> (length, "int"))
     end

let c_array_of_caml_array command param exp_in_params imp_in_params buffer =
  let gl_type =
    let open String in
    if starts_with ~prefix:"const " param.gl_type && ends_with ~suffix:" *" param.gl_type
    then sub param.gl_type 6 (length param.gl_type - 8)
    else if ends_with ~suffix:"const*" param.gl_type
    then sub param.gl_type 0 (length param.gl_type - 6)
    else failwith "c_array_of_caml_array: could not deduce element type"
  in
  let pname = replace_if_reserved_c_word param.pname in
  let length, length_type = get_length param exp_in_params imp_in_params in
  (* Array inputs with a "value_for" attribute: the OCaml array length must
     match the length looked up from the selector (value_length), and
     polymorphic (int) elements are converted according to the runtime value
     type of the selector (looked up by emit_c_function before the copies).
     Monomorphic (float, bool, int64) elements use their direct conversion. *)
  let length_expr, index_type, prologue = match param.value_for with
    | Some _ ->
       let length_var = sprintf "%s_length" pname in
       (length_var, "size_t",
        sprintf "    const size_t %s = %s;\n    if (Wosize_val(%s) != %s)\n        caml_invalid_argument(\"GL: %s: array length does not match the value_for selector\");\n"
          length_var length pname length_var command.proto.pname)
    | None -> (length, length_type, "")
  in
  let element = match param.caml_type with
    | Array Float -> sprintf "Double_array_field(%s, i)" pname
    | Array inner_caml_type ->
       (match param.value_for, monomorphic_payload param.caml_type with
        | Some _, None ->
           sprintf "C_value_by_type(%s_type, Field(%s, i))" pname pname
        | _ -> c_value_of_caml_value (sprintf "Field(%s, i)" pname) inner_caml_type)
    | _ -> failwith "c_array_of_caml_array: not an array"
  in
  bprintf buffer "%s" prologue;
  bprintf buffer "    %s %s_array[%s];\n" gl_type pname length_expr;
  bprintf buffer "    for (%s i = 0; i < %s; ++i)\n" index_type length_expr;
  bprintf buffer "        %s_array[i] = %s;\n" pname element

let caml_array_of_c_array param exp_in_params imp_in_params command buffer =
  let pname = replace_if_reserved_c_word param.pname in
  let inner_caml_type = match param.caml_type with
    | Array t -> t
    | _ -> failwith "caml_array_of_c_array: not an array"
  in
  bprintf buffer "    CAMLlocal1(caml_%s_array);\n" pname;
  let length, index_type = get_length param exp_in_params imp_in_params in
  if inner_caml_type = Float
  then bprintf buffer "    caml_%s_array = caml_alloc_float_array(%s);\n" pname length
  else bprintf buffer "    caml_%s_array = caml_alloc(%s, 0);\n" pname length;
  (* Monomorphic variants (float, bool, int64) have a fixed C element type:
     their conversion does not depend on the selector, so no runtime lookup
     is needed.  Only polymorphic (int) outputs look up the value type of the
     selector in the global gl_enums_value_type table (parallel to gl_enums,
     so the OCaml enum value is directly the index) and convert each element
     with the Val_by_type function. *)
  let is_monomorphic = monomorphic_payload inner_caml_type <> None in
  begin match param.value_for with
  | Some ref_pname when not is_monomorphic ->
     let ref_param = List.find (fun param -> param.pname = ref_pname) command.params in
     bprintf buffer "    const enum gl_value_type %s_type = gl_enums_value_type[Int_val(%s)];\n"
       pname (replace_if_reserved_c_word ref_param.pname)
  | _ -> ()
  end;
  bprintf buffer "    for (%s i = 0; i < %s; ++i)\n" index_type length;
  begin match inner_caml_type, param.value_for with
  | Float, _ ->
     bprintf buffer "        Store_double_array_field(caml_%s_array, i, %s_array[i]);\n" pname pname
  | Bool, _ ->
     bprintf buffer "        Field(caml_%s_array, i) = Val_bool(%s_array[i]);\n" pname pname
  | Int64, _ ->
     bprintf buffer "        Field(caml_%s_array, i) = caml_copy_int64(%s_array[i]);\n" pname pname
  | _, None ->
     let element = caml_value_of_c_value (sprintf "%s_array[i]" pname) inner_caml_type in
     bprintf buffer "        Field(caml_%s_array, i) = %s;\n" pname element
  | _, Some _ref_pname ->
     bprintf buffer "        Field(caml_%s_array, i) = Val_by_type(%s_type, %s_array[i]);\n" pname pname pname
  end

let prepare_c_output param exp_in_params imp_in_params buffer =
  let pname = replace_if_reserved_c_word param.pname in
  let gl_type =
    let open String in
    if ends_with ~suffix:" *" param.gl_type
    then sub param.gl_type 0 (length param.gl_type - 2)
    else failwith "prepare_c_output: could not deduce element type"
  in
  match param.caml_type with
  | Array _ ->
     let length, _ = get_length param exp_in_params imp_in_params in
     bprintf buffer "    %s %s_array[%s];\n" gl_type pname length
  | String ->
     let length, _ = get_length param exp_in_params imp_in_params in
     bprintf buffer "    CAMLlocal1(%s_string);\n" pname;
     bprintf buffer "    %s_string = caml_alloc_string(%s);\n" pname length
  | _ -> bprintf buffer "    %s %s;\n" gl_type pname

let filter_by_feature enums_by_name commands_by_name features =
  let filtered_enums_by_name = Hashtbl.create 4096 in
  let filtered_commands_by_name = Hashtbl.create 4096 in
  let rec loop = function
    | [] -> ()
    | hd :: tl ->
       List.iter (fun (name, _) -> Hashtbl.remove filtered_enums_by_name name) hd.removed_enums;
       List.iter (fun (name, _) -> Hashtbl.remove filtered_commands_by_name name) hd.removed_commands;
       List.iter Hashtbl.(fun (name, line) ->
         try replace filtered_enums_by_name name (find enums_by_name name)
         with Not_found -> warn_at "gl.xml" line "Required enum \"%s\" not found." name
       ) hd.required_enums;
       List.iter Hashtbl.(fun (name, line) ->
         try replace filtered_commands_by_name name (find commands_by_name name)
         with Not_found -> warn_at "gl.xml" line "Required command \"%s\" not found." name
       ) hd.required_commands;
       loop tl
  in
  loop features;
  let accessible_groups =
    Hashtbl.fold (fun _ command acc ->
        List.fold_left (fun acc param ->
            match param.caml_type with
            | Enum e | Array (Enum e) | List (Enum e) when not (List.mem e acc) -> e :: acc
            | _ -> acc
          ) acc (command.proto :: command.params)
      ) filtered_commands_by_name []
    |> Hashtbl.fold (fun _ enum acc ->
           match enum.value_group with
           | Some value_group when not (List.mem value_group acc) -> value_group :: acc
           | _ -> acc
         ) filtered_enums_by_name
  in
  Hashtbl.filter_map_inplace (fun _ enum ->
      let groups = List.filter (ListLabels.mem ~set:accessible_groups) enum.groups in
      if groups = [] then (
        warn_at "gl.xml" enum.line "Enum \"%s\" required but does not belong to any useable group; removed." enum.ename;
        None
      ) else Some {enum with groups}
    ) filtered_enums_by_name;
  filtered_enums_by_name, filtered_commands_by_name

let hash_enums_by_group enums_by_name =
  let enums_by_group = Hashtbl.create 4096 in
  Hashtbl.iter (fun _ enum ->
      List.iter (fun group ->
          let enums = Option.value (Hashtbl.find_opt enums_by_group group) ~default:[] in
          Hashtbl.replace enums_by_group group (enum :: enums)
        ) enum.groups
    ) enums_by_name;
  enums_by_group

let emit_caml_header caml_out api version =
  fprintf caml_out "(* Generated by GL-OCaml-Generator for API %s v%s. *)

open Bigarray

" (string_of_api api) version

let emit_c_header c_out api version =
  fprintf c_out "/* Generated by GL-OCaml-Generator for API %s v%s. */

#define GL_GLEXT_PROTOTYPES
#include <%s>
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/bigarray.h>
#include <assert.h>

#define CAMLvoid CAMLunused_start value unit CAMLunused_end

#ifndef Val_none
# define Val_none Val_int(0)
#endif

#define Pointer_val(v) (Tag_val(v) == 0 ? Caml_ba_data_val(Field((v), 0)) : (void*)(intnat)Int_val(Field((v), 0)))

static value Val_cptr(void* p)
{
    assert(((uintptr_t)p & 1) == 0);
    return (value)p | 1;
}

#define Cptr_val(t, v) ((t)((v) & ~1))

enum gl_value_type
{
    Enum,
    Int,
    Bool,
    Float,
    Int64,
    Unit
};

" (string_of_api api) version (get_gl_include_file_name api version)

(* Payload groups: groups whose enums carry a payload in the OCaml GADT.
   Seeds are the "value_for" selector groups; the payload then propagates
   transitively to any group sharing an enum with a payload group, but only
   to groups actually used in "plain" (non-selector) command parameters —
   groups used solely as value_group payloads are unaffected.  Commands
   using a propagated group in a plain parameter are emitted with a
   phantom payload ([<G] * 'a) enum so that existing calls still typecheck;
   the payload has no runtime representation (enum constructors are
   immediate integers). *)
let compute_payload_groups commands_by_name enums_by_name selector_groups =
  let plain_groups =
    Hashtbl.fold (fun _ command acc ->
        List.fold_left (fun acc param ->
            let is_selector =
              List.exists (fun other -> other.value_for = Some param.pname) command.params
            in
            match param.caml_type, is_selector with
            | (Enum g | Array (Enum g) | List (Enum g)), false when not (List.mem g acc) -> g :: acc
            | _ -> acc
          ) acc command.params
      ) commands_by_name []
  in
  (* Selector groups also used in plain parameters (no "value_for"
     attribute refers to them in that command): these commands likely
     miss a "value_for" attribute in the registry.  Warn so that such
     omissions can be detected and fixed. *)
  Hashtbl.iter (fun _ command ->
      List.iter (fun param ->
          let is_used_as_selector =
            List.exists (fun other -> other.value_for = Some param.pname) command.params
          in
          match param.caml_type, is_used_as_selector with
          | (Enum g | Array (Enum g) | List (Enum g)), false
               when List.mem g selector_groups ->
             warn_at "gl.xml" command.proto.line
               "Selector group \"%s\" is used without \"value_for\" in: %s."
               g command.proto.pname
          | _ -> ()
        ) command.params
    ) commands_by_name;
  let payload = Hashtbl.create 256 in
  List.iter (fun g -> Hashtbl.replace payload g true) selector_groups;
  let changed = ref true in
  while !changed do
    changed := false;
    Hashtbl.iter (fun _ enum ->
        let has_payload =
          enum.value_group <> None || enum.value_type <> None
          || List.exists (fun g -> Hashtbl.mem payload g) enum.groups
        in
        if has_payload then
          List.iter (fun g ->
              if List.mem g plain_groups && not (Hashtbl.mem payload g) then (
                Hashtbl.replace payload g true;
                changed := true
              )
            ) enum.groups
      ) enums_by_name
  done;
  let payload_groups = Hashtbl.fold (fun g _ acc -> g :: acc) payload [] in
  let propagated = List.filter (fun g -> not (List.mem g selector_groups)) payload_groups in
  payload_groups, propagated

let emit_caml_types caml_out buffer types enums_sorted_by_value selector_groups payload_groups =
  Buffer.clear buffer;
  (* 'typ/'kind rather than 'a/'b: see caml_type_of_param, these variables
     must not collide with the "value_for" payload variables. *)
  bprintf buffer "type ('typ, 'kind) pointer =
  | Memory of ('typ, 'kind, c_layout) Genarray.t
  | Offset of int

";
  List.iter (bprintf buffer "type %s [@@immediate]\n") types;
  bprintf buffer "\ntype 'k enum =\n";
  List.iter (fun enum ->
      let variant_type = sprintf "[<`%s]" (String.concat "|`" enum.groups) in
      let is_selector = List.exists (fun g -> List.mem g selector_groups) enum.groups in
      let is_propagated = List.exists (fun g -> List.mem g payload_groups) enum.groups in
      match enum.value_group, enum.value_type with
      | Some value_group, _ -> bprintf buffer "  | %s : (%s * [`%s] enum) enum\n" (to_pascal_case enum.ename) variant_type value_group
      | None, Some value_type -> bprintf buffer "  | %s : (%s * %s) enum\n" (to_pascal_case enum.ename) variant_type value_type
      | None, None when is_selector ->
         (* Enums of a "value_for" selector group without an explicit
            attribute default to an int payload, like the gl_enums_value_type
            C table, so that they can be passed to selector parameters. *)
         bprintf buffer "  | %s : (%s * int) enum\n" (to_pascal_case enum.ename) variant_type
      | None, None when is_propagated ->
         (* Enums that only belong to propagated (non-selector) groups carry
            a unit payload: it is a phantom marker with no meaning, it only
            lets plain parameters of propagated groups typecheck.  Selector
            enums keep a real payload, hence the case order above. *)
         bprintf buffer "  | %s : (%s * unit) enum\n" (to_pascal_case enum.ename) variant_type
      | None, None -> bprintf buffer "  | %s : %s enum\n" (to_pascal_case enum.ename) variant_type
    ) enums_sorted_by_value;
  bprintf buffer "\n";
  Buffer.output_buffer caml_out buffer

let emit_c_glenums_translation_table c_out buffer enums_sorted_by_value selector_groups =
  Buffer.clear buffer;
  bprintf buffer "const GLenum gl_enums[] = {\n";
  List.iter (fun enum -> bprintf buffer "    %s, // %s\n" enum.ename enum.value) enums_sorted_by_value;
  bprintf buffer "};\n\n";
  (* Type of the payload selected by each enum when it is used as a
     "value_for" selector.  This table is parallel to gl_enums, so the type
     of a selector s is gl_enums_value_type[Int_val(s)].  The cases mirror
     the OCaml constructors emitted by emit_caml_types: enums of a selector
     group without an explicit attribute default to Int, enums without any
     payload (including the phantom unit payload of propagated groups) get
     Unit, which raises an internal error at runtime if one is ever used as
     a selector (this cannot happen through the type system: it would be a
     bug). *)
  bprintf buffer "const enum gl_value_type gl_enums_value_type[] = {\n";
  List.iter (fun enum ->
      let is_selector = List.exists (fun g -> List.mem g selector_groups) enum.groups in
      let value_type = match enum.value_group, enum.value_type with
        | Some _, _ -> "Enum"
        | None, Some "int" -> "Int"
        | None, Some "bool" -> "Bool"
        | None, Some "float" -> "Float"
        | None, Some "int64" -> "Int64"
        | None, None when is_selector -> "Int"
        | None, None -> "Unit"
        | None, Some value_type ->
           warn_at "gl.xml" enum.line "unexpected value_type \"%s\" for enum \"%s\"; subtituting \"int\"." value_type enum.ename;
           "Int"
      in
      bprintf buffer "    %s, // %s\n" value_type enum.ename
    ) enums_sorted_by_value;
  bprintf buffer "};\n\n";
  (* Length of the output array selected by each enum when it is used as a
     "value_for" selector.  This table is parallel to gl_enums, so the length
     for a selector s is gl_enums_value_length[Int_val(s)].  The default is 1
     (scalar output); 0 means "variable length" and makes the generated stub
     raise an exception at runtime (see value_length_of_selector). *)
  bprintf buffer "const GLsizei gl_enums_value_length[] = {\n";
  List.iter (fun enum ->
      let value_length = match enum.value_length with
        | None -> 1
        | Some l ->
           (match int_of_string_opt l with
            | Some n -> n
            | None ->
               warn_at "gl.xml" enum.line "invalid value_length \"%s\" for enum \"%s\"; substituting 1."
                 l enum.ename;
               1)
      in
      bprintf buffer "    %d, // %s\n" value_length enum.ename
    ) enums_sorted_by_value;
  bprintf buffer "};\n\n";
  Buffer.output_buffer c_out buffer

let emit_c_static_functions c_out =
  fprintf c_out "static size_t find_value_offset(const int array[], size_t length, int value)
{
    size_t min = 0, max = length;
    while (min < max)
    {
        size_t mean = (min + max) / 2;
        if (array[mean] < value)
            min = mean + 1;
        else
            max = mean;
    }
    return min;
}

#define FIND_VALUE_OFFSET(array, value) find_value_offset(array, sizeof(array) / sizeof(*array), value)

static inline value Val_by_type(enum gl_value_type t, GLint p)
{
    switch (t)
    {
    case Enum:
        return Val_int(FIND_VALUE_OFFSET(gl_enums, p));
    case Bool:
        return Val_bool(p);
    case Float:
        caml_invalid_argument(\"GL: a float payload requires a float (fv) variant\");
    case Int64:
        caml_invalid_argument(\"GL: an int64 payload requires an int64 (i64v) variant\");
    case Unit:
        caml_failwith(\"GL: internal error: an enum without payload was used as a value_for selector\");
    default:
        return Val_int(p);
    }
}

/* Convert an OCaml value to a C integer/enum value, according to the runtime
   value type of the \"value_for\" selector.  Float and int64 payloads are
   rejected here: they are only valid with their dedicated monomorphic
   variant. */
static inline intnat C_value_by_type(enum gl_value_type t, value v)
{
    switch (t)
    {
    case Enum:
        return gl_enums[Int_val(v)];
    case Bool:
        return Bool_val(v);
    case Float:
        caml_invalid_argument(\"GL: a float payload requires a float (fv) variant\");
    case Int64:
        caml_invalid_argument(\"GL: an int64 payload requires an int64 (i64v) variant\");
    case Unit:
        caml_failwith(\"GL: internal error: an enum without payload was used as a value_for selector\");
    default:
        return Int_val(v);
    }
}

/* Length of the output array selected by a \"value_for\" selector, looked up
   in the gl_enums_value_length table (parallel to gl_enums).  A length of 0
   means \"variable length\": such outputs cannot be handled generically and
   raise an exception at runtime. */
static inline GLsizei value_length_of_selector(value selector)
{
    GLsizei length = gl_enums_value_length[Int_val(selector)];
    if (length == 0)
        caml_failwith(\"GL: variable-length output cannot be converted automatically\");
    return length;
}

/* --- Helpers for the glGetUniform{f,i,ui}v replacement stubs (overrides/) --- */

/* Number of components of one element of the given uniform type: a whole
   matrix for matrix types (returned in column-major order), a vector for
   vector types, one value otherwise.  Types not listed explicitly
   (samplers, images, atomic counters) are scalar integers. */
static inline GLsizei uniform_type_components(GLenum type)
{
    switch (type)
    {
    case GL_FLOAT_VEC2: case GL_INT_VEC2:
    case GL_UNSIGNED_INT_VEC2: case GL_BOOL_VEC2:
        return 2;
    case GL_FLOAT_VEC3: case GL_INT_VEC3:
    case GL_UNSIGNED_INT_VEC3: case GL_BOOL_VEC3:
        return 3;
    case GL_FLOAT_VEC4: case GL_INT_VEC4:
    case GL_UNSIGNED_INT_VEC4: case GL_BOOL_VEC4:
        return 4;
    case GL_FLOAT_MAT2: return 4;
    case GL_FLOAT_MAT3: return 9;
    case GL_FLOAT_MAT4: return 16;
    case GL_FLOAT_MAT2x3: case GL_FLOAT_MAT3x2: return 6;
    case GL_FLOAT_MAT2x4: case GL_FLOAT_MAT4x2: return 8;
    case GL_FLOAT_MAT3x4: case GL_FLOAT_MAT4x3: return 12;
    default: return 1;
    }
}

static inline GLboolean uniform_type_is_matrix(GLenum type)
{
    switch (type)
    {
    case GL_FLOAT_MAT2: case GL_FLOAT_MAT3: case GL_FLOAT_MAT4:
    case GL_FLOAT_MAT2x3: case GL_FLOAT_MAT2x4:
    case GL_FLOAT_MAT3x2: case GL_FLOAT_MAT3x4:
    case GL_FLOAT_MAT4x2: case GL_FLOAT_MAT4x3:
        return 1;
    default:
        return 0;
    }
}

/* Find the declared type of the active uniform variable at `location`.
   Each element of an array uniform has its own location (one location per
   element for non-matrix types), so array elements are supported; matrices
   are only found at their base location.  Returns 1 if found, 0 otherwise. */
static GLboolean find_active_uniform_type(GLuint program, GLint location, GLenum *type)
{
    GLint count = 0, bufSize = 0, i;
    glGetProgramiv(program, GL_ACTIVE_UNIFORMS, &count);
    if (count <= 0)
        return 0;
    glGetProgramiv(program, GL_ACTIVE_UNIFORM_MAX_LENGTH, &bufSize);
    GLchar name[bufSize > 0 ? bufSize : 1];
    for (i = 0; i < count; ++i)
    {
        GLsizei length;
        GLint size, base;
        GLenum t;
        glGetActiveUniform(program, i, bufSize, &length, &size, &t, name);
        base = glGetUniformLocation(program, name);
        if (base == location
            || (size > 1 && !uniform_type_is_matrix(t)
                && location > base && location < base + size))
        {
            *type = t;
            return 1;
        }
    }
    return 0;
}

/* Number of values that a glGetUniform* call writes for the uniform at
   `location`, derived from its declared type (one array element, or a
   whole matrix).  Raises Invalid_argument with `error_message` if no
   active uniform exists at this location. */
static GLsizei get_uniform_count(GLuint program, GLint location, const char *error_message)
{
    GLenum type;
    if (!find_active_uniform_type(program, location, &type))
        caml_invalid_argument(error_message);
    return uniform_type_components(type);
}

"

let emit_caml_function
      caml_out command
      exp_in_params all_explicit_outputs
      needs_byte_version needs_block_allocation payload_groups =
  (* Type variables are shared by all the parameters linked to the same
     "value_for" selector: the selector parameter itself, the parameters
     carrying a "value_for" attribute that references it, and the outputs
     converted according to it.  Each distinct selector gets its own fresh
     variable, assigned when first encountered while emitting the signature,
     so that variables appear in order ('a, 'b, ...) without gaps.  This
     also means commands with several different "value_for" attributes no
     longer unify their payloads.  Propagated (phantom payload) parameters
     draw fresh variables from the same counter, so no two independent
     payloads are ever unified.  Monomorphic groups (float, bool, int64)
     have a concrete payload type and consume no variable. *)
  let counter = ref 0 in
  let fresh_type_var () =
    incr counter;
    if !counter <= 26
    then sprintf "'%c" (Char.chr (Char.code 'a' + !counter - 1))
    else sprintf "'v%d" !counter
  in
  let value_for_vars = Hashtbl.create 8 in
  let value_for_var selector_pname =
    match Hashtbl.find_opt value_for_vars selector_pname with
    | Some var -> var
    | None ->
       let var = fresh_type_var () in
       Hashtbl.add value_for_vars selector_pname var;
       var
  in
  let function_type = match exp_in_params with
    | [] -> "unit"
    | _ ->
       List.map (fun param ->
           if param.caml_type = Unimplemented then
             warn_at "gl.xml" param.line "No OCaml replacement for parameter \"%s\" of type \"%s\" in command %s."
               param.pname param.gl_type command.proto.pname;
           if param.value_for <> None then
             (* Monomorphic variants (fv, bool, int64) have a concrete
                payload type; only the int variant is polymorphic.
                Array inputs keep their array shape: the stub copies them
                to a C array whose length is looked up from the selector. *)
             let selector_pname = Option.get param.value_for in
             let payload_type suffix =
               match monomorphic_payload param.caml_type with
               | Some t -> t ^ suffix
               | None -> value_for_var selector_pname ^ suffix
             in
             sprintf "%s:%s" (replace_if_reserved_caml_word param.pname)
               (match param.caml_type with
                | Array _ -> payload_type " array"
                | _ -> payload_type "")
           else if List.exists (fun other -> other.value_for = Some param.pname) command.params then
             let[@warning "-8"] Enum gl_group = param.caml_type in
             let ref_param = List.find (fun other -> other.value_for = Some param.pname) command.params in
             let payload =
               match monomorphic_payload ref_param.caml_type with
               | Some t -> t
               | None -> value_for_var param.pname
             in
             sprintf "%s:([`%s] * %s) enum" (replace_if_reserved_caml_word param.pname) gl_group payload
           else
             match propagated_param_type payload_groups fresh_type_var param.caml_type with
             | Some t -> sprintf "%s:%s" (replace_if_reserved_caml_word param.pname) t
             | None -> sprintf "%s:%s" (replace_if_reserved_caml_word param.pname) (string_of_caml_type param.caml_type)
         ) exp_in_params
       |> String.concat " -> "
  in
  let result_type = match all_explicit_outputs with
    | [] -> "unit"
    | _ ->
       List.map (fun param ->
           if param.caml_type = Unimplemented then
             warn_at "gl.xml" param.line "No OCaml replacement for output \"%s\" of type \"%s\" in command %s."
               param.pname param.gl_type command.proto.pname;
           if param.value_for = None then
             string_of_caml_type param.caml_type
           else
             let selector_pname = Option.get param.value_for in
             let payload_type suffix =
               match monomorphic_payload param.caml_type with
               | Some t -> t ^ suffix
               | None -> value_for_var selector_pname ^ suffix
             in
             match param.caml_type with
             | Array _ -> payload_type " array"
             | _ -> payload_type ""
         ) all_explicit_outputs
       |> String.concat " * "
  in
  let stub_names = match needs_byte_version with
    | true -> sprintf "\"caml_%s_byte\" \"caml_%s\"" command.proto.pname command.proto.pname
    | false -> sprintf "\"caml_%s\"" command.proto.pname
  in
  let attributes = match needs_block_allocation with
    | true -> ""
    | false -> " [@@noalloc]"
  in
  fprintf caml_out "external %s : %s -> %s = %s%s\n"
    (remove_gl_prefix command.proto.pname) function_type result_type stub_names attributes

let emit_c_function
      c_out buffer command
      input_params exp_in_params imp_in_params
      output_params all_explicit_outputs
      needs_byte_version needs_block_allocation =
  let stub_params = match exp_in_params with
    | [] -> "CAMLvoid"
    | _ ->
       List.map (fun param ->
           sprintf "value %s" (replace_if_reserved_c_word param.pname)
         ) exp_in_params
       |> String.concat ", "
  in
  fprintf c_out "CAMLprim value caml_%s(%s)\n{\n" command.proto.pname stub_params;
  Buffer.clear buffer;
  begin try
    if needs_block_allocation then
      bprintf buffer "    CAMLparam0();\n";
    List.iter (fun param ->
        let pname = replace_if_reserved_c_word param.pname in
        match List.find_opt (fun other -> other.length = Some param.pname) input_params with
        | Some other_param ->
           let other_pname = replace_if_reserved_c_word other_param.pname in
           let expr = match other_param.caml_type with
             | Array _ | String -> sprintf "Wosize_val(%s)" other_pname
             | Bigarray _ -> sprintf "caml_ba_byte_size(Caml_ba_array_val(%s))" other_pname
             | _ -> failwith (sprintf "input parameter %s is length of dimension-less parameter %s" pname other_pname)
           in
           bprintf buffer "    const %s %s = %s;\n" param.gl_type pname expr
        | None -> failwith (sprintf "input parameter %s is implicit but no other parameter relates to it" pname)
      ) imp_in_params;
    (* For input parameters with a "value_for" attribute, look up the value
       type of the referenced selector once, before the call.  This must
       happen before the array copies below, which convert polymorphic
       elements with C_value_by_type. *)
    List.iter (fun param ->
        match param.value_for, param.caml_type with
        (* Monomorphic inputs (float, bool, int64 payloads) convert
           directly and pass the value to the call: no runtime lookup is
           needed. *)
        | Some _, _ when monomorphic_payload param.caml_type <> None -> ()
        | Some ref_pname, _ ->
           let pname = replace_if_reserved_c_word param.pname in
           let ref_param = List.find (fun p -> p.pname = ref_pname) command.params in
           bprintf buffer "    const enum gl_value_type %s_type = gl_enums_value_type[Int_val(%s)];\n"
             pname (replace_if_reserved_c_word ref_param.pname)
        | None, _ -> ()
      ) exp_in_params;
    List.iter (fun param ->
        match param.caml_type with
        | Array _ -> c_array_of_caml_array command param exp_in_params imp_in_params buffer
        | _ -> ()
      ) exp_in_params;
    List.iter (fun param -> prepare_c_output param exp_in_params imp_in_params buffer) output_params;
    if command.proto.caml_type = Unit
    then bprintf buffer "    %s(" command.proto.pname
    else bprintf buffer "    %s result = %s(" command.proto.gl_type command.proto.pname;
    let call_params =
      List.map (fun param ->
          let pname = replace_if_reserved_c_word param.pname in
          if List.memq param output_params then
            match param.caml_type with
            | Array _ -> pname ^ "_array"
            | String -> sprintf "Bytes_val(%s_string)" pname
            | _ -> "&" ^ pname
          else if List.memq param imp_in_params then
            replace_if_reserved_c_word pname
          else (match param.caml_type with
              (* Array inputs are copied to a local C array by
                 c_array_of_caml_array (which handles "value_for"
                 element conversion); always pass that copy. *)
              | Array _ -> pname ^ "_array"
              | _ when param.value_for = None ->
                 c_value_of_caml_value pname param.caml_type
              | _ when monomorphic_payload param.caml_type <> None ->
                 (* Monomorphic variant (float, bool, int64): the payload
                    type is fixed by the signature, convert directly. *)
                 c_value_of_caml_value pname param.caml_type
              | _ ->
                 (* Polymorphic (int) variant: the type of the value depends
                    on the referenced "value_for" selector at runtime;
                    convert with C_value_by_type (a float or int64 payload
                    is rejected). *)
                 sprintf "(%s)C_value_by_type(%s_type, %s)" param.gl_type pname pname))
        command.params
      |> String.concat ", "
    in
    bprintf buffer "%s);\n" call_params;
    List.iter (fun param ->
        match param.caml_type with
        | Array _ -> caml_array_of_c_array param exp_in_params imp_in_params command buffer
        | _ -> ()
      ) all_explicit_outputs;
    (* For scalar output parameters with a "value_for" attribute (array
       outputs emit their own lookup in caml_array_of_c_array), look up the
       value type of the referenced selector once, before building the
       return value.  Monomorphic variants (float, bool, int64) convert
       directly and need no lookup. *)
    List.iter (fun param ->
        match param.value_for, param.caml_type with
        | Some _, (Array _ | Float | Bool | Int64) -> ()
        | Some ref_pname, _ ->
           let pname = replace_if_reserved_c_word param.pname in
           let ref_param = List.find (fun p -> p.pname = ref_pname) command.params in
           bprintf buffer "    const enum gl_value_type %s_type = gl_enums_value_type[Int_val(%s)];\n"
             pname (replace_if_reserved_c_word ref_param.pname)
        | None, _ -> ()
      ) all_explicit_outputs;
    (* Scalar outputs with a "value_for" attribute are converted with
       Val_by_type, except monomorphic variants (float, bool, int64) which
       use their usual direct conversion; array outputs use their usual
       conversion. *)
    let output_caml_value param var =
      match param.value_for, param.caml_type with
      | Some _, (Array _ | Float | Bool | Int64) | None, _ -> caml_value_of_c_value var param.caml_type
      | Some _, _ ->
         sprintf "Val_by_type(%s_type, %s)" (replace_if_reserved_c_word param.pname) var
    in
    let return_value = match all_explicit_outputs with
      | [] -> "Val_unit"
      | [ param ] when param == command.proto -> output_caml_value param "result"
      | [ param ] ->
         let pname = replace_if_reserved_c_word param.pname in
         if param.caml_type = String
         then pname ^ "_string"
         else output_caml_value param pname
      | _ ->
         bprintf buffer "    CAMLlocal1(result_tuple);\n";
         bprintf buffer "    result_tuple = caml_alloc(%d, 0);\n" (List.length all_explicit_outputs);
         List.iteri (fun i param ->
             let value =
               if param == command.proto then
                 output_caml_value param "result"
               else
                 let pname = replace_if_reserved_c_word param.pname in
                 if param.caml_type = String
                 then pname ^ "_string"
                 else output_caml_value param pname
             in
             bprintf buffer "    Field(result_tuple, %d) = %s;\n" i value
           ) all_explicit_outputs;
         "result_tuple"
    in
    if needs_block_allocation
    then bprintf buffer "    CAMLreturn(%s);\n" return_value
    else bprintf buffer "    return %s;\n" return_value
  with Failure error ->
    Buffer.clear buffer;
    List.iter (fun param -> bprintf buffer "    (void)%s;\n" (replace_if_reserved_c_word param.pname)) exp_in_params;
    (* Put the detailed error in a comment rather than in the failwith
       string: error messages may contain characters that would break a C
       string literal (e.g. double quotes). *)
    bprintf buffer "    /* %s */\n" error;
    bprintf buffer "    caml_failwith(\"GL.%s: error during command generation\");\n" (remove_gl_prefix command.proto.pname)
  end;
  bprintf buffer "}\n\n";
  if needs_byte_version then (
    let call_params =
      List.mapi (fun i _ -> sprintf "val_array[%d]" i) exp_in_params
      |> String.concat ", "
    in
    bprintf buffer "CAMLprim value caml_%s_byte(value* val_array, int val_count)\n{\n    (void)val_count;\n    return caml_%s(%s);\n}\n\n"
      command.proto.pname command.proto.pname call_params
  );
  Buffer.output_buffer c_out buffer

(* When several parameters (inputs and/or outputs) share the same length
   parameter, use plain OCaml arrays for all of them instead of bigarrays, to
   reflect the semantic relation between them (e.g. uniformIndices and params
   in glGetActiveUniformsiv both have uniformCount elements). *)
let retype_params_with_shared_length command =
  let all_params = command.proto :: command.params in
  let length_use_count l =
    List.length (List.filter (fun param -> param.length = Some l) all_params)
  in
  let bigarray_to_array = function
    | Bigarray ("int32", _) | Bigarray ("nativeint", _) | Bigarray ("char", _) -> Some (Array Int)
    | Bigarray ("int64", _) -> Some (Array Int64)
    | Bigarray ("float32", _) | Bigarray ("float64", _) -> Some (Array Float)
    | _ -> None
  in
  let adjust param =
    match param.length with
    | Some l when length_use_count l >= 2 ->
       (match bigarray_to_array param.caml_type with
        | Some caml_type -> {param with caml_type}
        | None -> param)
    | _ -> param
  in
  {command with params = List.map adjust command.params}

let partition_params_in_out params =
  List.partition (fun param ->
      not (String.ends_with ~suffix:"*" param.gl_type)
      || (String.starts_with ~prefix:"const" param.gl_type)
    ) params

let partition_params_exp_imp params =
  List.partition (fun param ->
      List.for_all (fun other -> other.length <> Some param.pname) params
    ) params

let emit_functions caml_out c_out buffer commands_by_name payload_groups =
  Hashtbl.to_seq_values commands_by_name
  |> List.of_seq
  |> List.sort (fun c1 c2 -> String.compare c1.proto.pname c2.proto.pname)
  |> List.iter (fun command ->
         let command = retype_params_with_shared_length command in
         let input_params, output_params = partition_params_in_out command.params in
         let exp_in_params, imp_in_params = partition_params_exp_imp input_params in
         let exp_out_params, imp_out_params = partition_params_exp_imp output_params in
         if imp_out_params <> [] then (
           List.map (fun param -> param.pname) imp_out_params
           |> String.concat "\", \""
           |> warn_at "gl.xml" command.line "Command \"%s\" has implicit output(s) %s.\n%!" command.proto.pname
         );
         let all_explicit_outputs =
           if command.proto.caml_type = Unit
           then exp_out_params
           else command.proto :: exp_out_params
         in
         let needs_byte_version = List.compare_length_with exp_in_params 5 > 0 in
         let needs_block_allocation =
           List.compare_length_with all_explicit_outputs 1 > 0
           || List.exists (fun param -> is_caml_type_block param.caml_type) all_explicit_outputs
         in
         Debug.emit_C_prototype_comment command caml_out c_out;
         let override_caml_filename = sprintf "overrides/%s.ml" command.proto.pname in
         if Sys.file_exists override_caml_filename then
           output_file caml_out override_caml_filename
         else
           emit_caml_function caml_out command
             exp_in_params all_explicit_outputs
             needs_byte_version needs_block_allocation payload_groups;
         let override_c_filename = sprintf "overrides/%s.c" command.proto.pname in
         if Sys.file_exists override_c_filename then (
           output_file c_out override_c_filename;
           output_char c_out '\n'
         ) else
           emit_c_function c_out buffer command
             input_params exp_in_params imp_in_params
             output_params all_explicit_outputs
             needs_byte_version needs_block_allocation
       )

let () =
  let caml_out, c_out = open_out "GL.ml", open_out "GL_stubs.c" in
  let raw_enums_by_name, raw_commands_by_name, features =
    try Registry.load "gl.xml"
    with Xmlm.Error ((l, c), error) ->
      warn_at "gl.xml" l "Xmlm.Error at character %d: %s" c (Xmlm.error_message error);
      exit 1
  in
  let api, version = GLES2_API, "3.2" in
  let features = List.filter (fun f -> f.api = api && f.version <= version) features in
  let enums_by_name, commands_by_name = filter_by_feature raw_enums_by_name raw_commands_by_name features in
  let types =
    Hashtbl.fold (fun _ command acc ->
        List.fold_left (fun acc param ->
            match param.caml_type with
            | Type t when t <> "pointer" && not (List.mem t acc) -> t :: acc
            | _ -> acc
          ) acc (command.proto :: command.params)
      ) commands_by_name []
  in
  (* DEBUG *)
(*
  Debug.print_features_short features;
  eprintf "\n%!";
  let enums_by_group = hash_enums_by_group enums_by_name in
  Debug.print_groups enums_by_group;
  eprintf "\n%!";
  Debug.print_empty_groups commands_by_name enums_by_group;
  eprintf "\n%!";
  Debug.print_identical_groups enums_by_group;
  eprintf "\n%!";
  Debug.print_groups_partition enums_by_group;
  eprintf "\n%!";
 *)
  (* /DEBUG *)
  let buffer = Buffer.create 4087 in
  emit_caml_header caml_out api version;
  emit_c_header c_out api version;
  let enums_sorted_by_value =
    Hashtbl.to_seq_values enums_by_name
    |> Seq.map (fun enum -> int_of_string enum.value, enum)
    |> List.of_seq
    |> List.sort (fun e1 e2 -> fst e1 - fst e2)
    |> List.map snd
  in
  let selector_groups =
    Hashtbl.fold (fun _ command acc ->
        List.fold_left (fun acc param ->
            match param.value_for with
            | None -> acc
            | Some ref_pname ->
               (match List.find_opt (fun p -> p.pname = ref_pname) command.params with
                | Some { caml_type = Enum group; _ } when not (List.mem group acc) -> group :: acc
                | _ -> acc))
          acc command.params)
      commands_by_name []
  in
  let payload_groups, propagated_groups =
    compute_payload_groups commands_by_name enums_by_name selector_groups
  in
  (* Note on propagated groups: these are not selector groups, but they
     receive a payload by propagation (enum shared with a payload group).
     If this list ever grows unexpectedly, inspect the newly shared enums. *)
  if propagated_groups <> [] then
    warn_at "gl.xml" 0 "Payload propagated to %d non-selector groups: %s"
      (List.length propagated_groups)
      (String.concat ", " (List.sort String.compare propagated_groups));
  emit_caml_types caml_out buffer types enums_sorted_by_value selector_groups payload_groups;
  emit_c_glenums_translation_table c_out buffer enums_sorted_by_value selector_groups;
  Buffer.reset buffer;
  emit_c_static_functions c_out;
  emit_functions caml_out c_out buffer commands_by_name payload_groups;
  close_out caml_out;
  close_out c_out;
  eprintf "Generated in %.6f seconds (CPU time).\n%!" (Sys.time ())

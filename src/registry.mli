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

type command = {
    proto: param;
    params: param list;
    alias: string;
    line: int;
  }

type api = GL_API | GLES1_API | GLES2_API | GLSC2_API

val string_of_api : api -> string

type profile = Common | Core | Compatibility

val string_of_profile : profile -> string

type feature_list = {
    api: api;
    version: string;
    profile: profile;
    required_enums: (string * int) list;
    required_commands: (string * int) list;
    removed_enums: (string * int) list;
    removed_commands: (string * int) list;
  }

val load :
  string ->
  (string, enum) Hashtbl.t * (string, command) Hashtbl.t * feature_list list

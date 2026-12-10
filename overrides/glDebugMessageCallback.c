#include <caml/callback.h>
/* The function declaration for caml_fatal_uncaught_exception() in
   printexc.h is conditioned by the definition of CAML_INTERNALS. */
#define CAML_INTERNALS
#include <caml/printexc.h>
#undef CAML_INTERNALS

void GL_APIENTRY glDebugMessageCallback_callback(
    GLenum source, GLenum type, GLuint id, GLenum severity, GLsizei length,
    const GLchar* message, const void* userParam)
{
    value args[5];
    args[0] = Val_int(FIND_VALUE_OFFSET(gl_enums, source));
    args[1] = Val_int(FIND_VALUE_OFFSET(gl_enums, type));
    args[2] = Val_int(id);
    args[3] = Val_int(FIND_VALUE_OFFSET(gl_enums, severity));
    args[4] = caml_alloc_initialized_string(length, message);
    value result = caml_callbackN_exn(*(const value*)userParam, 5, args);
    if (Is_exception_result(result))
        caml_fatal_uncaught_exception(Extract_exception(result));
}

CAMLprim value caml_glDebugMessageCallback(value callback)
{
    static value closure = Val_unit;
    if (closure == Val_unit)
        caml_register_generational_global_root(&closure);
    caml_modify_generational_global_root(&closure, callback);
    glDebugMessageCallback(glDebugMessageCallback_callback, &closure);
    return Val_unit;
}

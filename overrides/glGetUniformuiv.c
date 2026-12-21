/* Replacement for the generated stub: see glGetUniformfv.c. */
CAMLprim value caml_glGetUniformuiv(value program, value location)
{
    CAMLparam0();
    CAMLlocal1(caml_params_array);
    GLsizei count = get_uniform_count(Int_val(program), Int_val(location),
                                      "GL: getUniformuiv: no active uniform at this location");
    GLuint params_array[count];
    GLsizei i;
    for (i = 0; i < count; ++i)
        params_array[i] = 0;
    glGetUniformuiv(Int_val(program), Int_val(location), params_array);
    caml_params_array = caml_alloc(count, 0);
    for (i = 0; i < count; ++i)
        Field(caml_params_array, i) = Val_int(params_array[i]);
    CAMLreturn(caml_params_array);
}

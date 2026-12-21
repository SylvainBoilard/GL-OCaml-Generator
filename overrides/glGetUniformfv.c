/* Replacement for the generated stub: the number of values written by
   glGetUniformfv depends on the declared type of the uniform at
   `location` (one array element, or a whole matrix in column-major
   order), which the registry cannot express.  It is derived at runtime
   with glGetActiveUniform/glGetUniformLocation (see get_uniform_count
   in the generated helpers).  The C array is zero-initialized so that
   no uninitialized stack data is returned if GL writes nothing. */
CAMLprim value caml_glGetUniformfv(value program, value location)
{
    CAMLparam0();
    CAMLlocal1(caml_params_array);
    GLsizei count = get_uniform_count(Int_val(program), Int_val(location),
                                      "GL: getUniformfv: no active uniform at this location");
    GLfloat params_array[count];
    GLsizei i;
    for (i = 0; i < count; ++i)
        params_array[i] = 0;
    glGetUniformfv(Int_val(program), Int_val(location), params_array);
    caml_params_array = caml_alloc_float_array(count);
    for (i = 0; i < count; ++i)
        Store_double_array_field(caml_params_array, i, params_array[i]);
    CAMLreturn(caml_params_array);
}

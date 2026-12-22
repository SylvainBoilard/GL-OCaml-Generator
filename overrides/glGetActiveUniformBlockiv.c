/* Replacement for the generated stub: GL_UNIFORM_BLOCK_ACTIVE_UNIFORM_INDICES
   is a variable-length output (value_length = 0) whose length is the number
   of active uniforms of the block, which must be queried first through
   GL_UNIFORM_BLOCK_ACTIVE_UNIFORMS.  Other pnames have a fixed length of 1
   and are handled like the generated stub. */
CAMLprim value caml_glGetActiveUniformBlockiv(value program, value uniformBlockIndex, value pname)
{
    CAMLparam0();
    CAMLlocal1(caml_params_array);
    GLsizei count = gl_enums_value_length[Int_val(pname)];
    if (count == 0)
    {
        GLint num_uniforms = 0;
        glGetActiveUniformBlockiv(Int_val(program), Int_val(uniformBlockIndex),
                                  GL_UNIFORM_BLOCK_ACTIVE_UNIFORMS, &num_uniforms);
        count = num_uniforms;
    }
    if (count == 0)
        CAMLreturn(Atom(0)); /* empty array: no active uniform in the block */
    GLint params_array[count];
    for (GLsizei i = 0; i < count; ++i)
        params_array[i] = 0;
    glGetActiveUniformBlockiv(Int_val(program), Int_val(uniformBlockIndex),
                              gl_enums[Int_val(pname)], params_array);
    caml_params_array = caml_alloc(count, 0);
    const enum gl_value_type params_type = gl_enums_value_type[Int_val(pname)];
    for (GLsizei i = 0; i < count; ++i)
        Field(caml_params_array, i) = Val_by_type(params_type, params_array[i]);
    CAMLreturn(caml_params_array);
}

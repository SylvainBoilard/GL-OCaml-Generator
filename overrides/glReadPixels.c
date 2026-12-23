CAMLprim value caml_glReadPixels(value x, value y, value width, value height, value format, value type)
{
    CAMLparam0();
    int old_pack_alignment;
    CAMLlocal1(pixels);
    int kind, size, packed, elems;
    GLenum fmt = gl_enums[Int_val(format)];
    GLenum typ = gl_enums[Int_val(type)];
    readpixels_type_info(typ, &kind, &size, &packed);
    elems = packed ? 1 : readpixels_format_components(fmt);
    pixels = caml_ba_alloc_dims(kind | CAML_BA_C_LAYOUT, 2, NULL,
                                Nativeint_val(width) * elems, Nativeint_val(height));
    glGetIntegerv(GL_PACK_ALIGNMENT, &old_pack_alignment);
    glPixelStorei(GL_PACK_ALIGNMENT, 1);
    glReadPixels(Int_val(x), Int_val(y), Int_val(width), Int_val(height), fmt, typ, Caml_ba_data_val(pixels));
    glPixelStorei(GL_PACK_ALIGNMENT, old_pack_alignment);
    CAMLreturn(pixels);
}

CAMLprim value caml_glReadPixels_byte(value* val_array, int val_count)
{
    (void)val_count;
    return caml_glReadPixels(val_array[0], val_array[1], val_array[2], val_array[3], val_array[4], val_array[5]);
}

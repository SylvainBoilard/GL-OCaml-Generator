/* Our caml_glReadPixels override always allocates a large
   enough buffer, and using glReadnpixels with a buffer
   too small is an error anyway; defer to it entierly. */
CAMLprim value caml_glReadPixels(value x, value y, value width, value height, value format, value type);

CAMLprim value caml_glReadnPixels(value x, value y, value width, value height, value format, value type)
{
    return caml_glReadPixels(x, y, width, height, format, type);
}

CAMLprim value caml_glReadnPixels_byte(value* val_array, int val_count)
{
    (void)val_count;
    return caml_glReadPixels(val_array[0], val_array[1], val_array[2], val_array[3], val_array[4], val_array[5]);
}

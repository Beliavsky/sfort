! ISO_C_BINDING (F2003): the kinds of the C types (with gfortran's values on
! this system: C_LONG is 4 on Windows, 8 elsewhere), the special characters
! and C_SIZEOF, of scalars and arrays (INTEGER(C_SIZE_T)).
program iso_c_binding_kinds
use iso_c_binding
print *, 'c_int', c_int
print *, 'c_short', c_short
print *, 'c_long', c_long
print *, 'c_long_long', c_long_long
print *, 'c_signed_char', c_signed_char
print *, 'c_size_t', c_size_t
print *, 'c_int8_t', c_int8_t, c_int16_t, c_int32_t, c_int64_t, c_int128_t
print *, 'least', c_int_least8_t, c_int_least16_t, c_int_least32_t, c_int_least64_t, c_int_least128_t
print *, 'fast', c_int_fast8_t, c_int_fast16_t, c_int_fast32_t, c_int_fast64_t, c_int_fast128_t
print *, 'c_intmax_t', c_intmax_t, c_intptr_t, c_ptrdiff_t
print *, 'c_float', c_float, c_double, c_long_double, c_float128
print *, 'cplx', c_float_complex, c_double_complex, c_long_double_complex, c_float128_complex
print *, 'c_bool', c_bool, c_char
print *, iachar(c_null_char), iachar(c_alert), iachar(c_backspace), iachar(c_form_feed), iachar(c_new_line), &
   iachar(c_carriage_return), iachar(c_horizontal_tab), iachar(c_vertical_tab)
print *, c_sizeof(1_c_int), c_sizeof(1.0_c_double), c_sizeof([1.0_c_float, 2.0_c_float]), c_sizeof((1.0d0, 1.0d0))
end program iso_c_binding_kinds

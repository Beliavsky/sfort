# Feature status

A checklist of Fortran language features and whether sfort supports them. Its
rows are those of [rfortran's checklist](https://github.com/Beliavsky/rfortran/blob/main/docs/feature-status.md),
so the two can be compared line by line, followed by a few rows for sfort's own
features. For a shorter list, see [unsupported features](unsupported-features.md),
generated from this page by `python tools/feature_status.py`. The README's
[What is supported](../README.md#what-is-supported) section has the details.

| Mark | Meaning |
|---|---|
| ✅ | Supported in the usual forms. Restrictions may still apply; see the notes. |
| 🟡 | Partly supported: common forms work, but notable forms are rejected. |
| ❌ | Not supported. sfort reports an error at compile time. |
| ➖ | Does not apply to sfort. |

The marks were checked on 2026-12-02 by running small programs with sfort and
comparing their output with gfortran's. The **Tests** column names the tests
that cover each row:
- `tests/programs/NAME.f90` runs and must match gfortran.
- `tests/errors/NAME.f90` must be rejected with the message it gives. Each
  `unsupported_*` test is a form sfort rejects, so when that form is
  implemented, its test fails: update the row, and make the test a program
  test.
- `tests/multi/NAME` is a program of several files.

`python tests/run_tests.py` checks that every test named here exists, and
that every row marked ❌ or 🟡 names one.

The **Introduced** column gives the first Fortran standard with the feature,
as in rfortran's checklist: F90 means Fortran 90, F95 Fortran 95, and so on;
**F77 or earlier** groups older features; **Mixed** means the row combines
revisions; **N/A** is compiler behavior rather than language.

## Source form and declarations

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| Free source form (`.f90`, `.f95`, `.f03`, `.f08`) | F90 | ✅ | Every file is read as free form, whatever its extension | hello_arith |
| Standard conformance checks (`-std=f90` ... `f2023`, `legacy`) | N/A | 🟡 | Features of later standards, extensions and deleted features are errors, obsolescent ones warnings; statements, constructs, attributes, intrinsic procedures and modules, I/O specifiers, constant formats, constructors, ALLOCATABLE dummies and components, line length. Not every rule yet; `tools/std_compare.py` checks against gfortran | std_do_concurrent, std_intrinsic_norm2, std_intrinsic_split, std_bracket_constructor, std_allocatable_component, std_conditional_expression, std_sized_type, std_double_complex, std_arithmetic_if_deleted, std_arithmetic_if_obsolescent, std_format_g0, std_line_length, std_unknown, std_newunit, std_mold, std_constructor_keywords, std_intrinsic_module |
| Fixed source form (`.f`, `.for`, `.ftn`, `.f77`, `.fpp`) | F77 or earlier | 🟡 | By suffix, or `-ffixed-form` / `-ffree-form`; `-ffixed-line-length-n` (72 by default, `none`). Comment lines (C, c, *, D, !), labels, continuation lines (splitting tokens and strings), tab-format lines, text past the line length ignored, INCLUDE files in the form of their includer, `.F` preprocessed first. Units of fixed-form files have implicit typing by default. Blanks are significant, as in free form: `DO10I=1,N` and names with blanks in them are not supported | fixed_form, fixed_form_files, fixed_form_external_type, fixed_form_error_position, fixed_form_implicit_none, fixed_form_long_line |
| C preprocessor (`#if`, `#ifdef`, `#define`, `#include`, ...) | Extension | ✅ | As gfortran's cpp (traditional mode), for `.F90`, `.F` and the other suffixes gfortran preprocesses, or with `-cpp`; `-D`, `-U`, `-I`. #if, #ifdef, #ifndef, #elif, #elifdef, #elifndef, #else, #endif, #define and #undef (object-like and function-like macros, replaced outside strings), #include, #error, #warning, __LINE__, __FILE__, __DATE__, __TIME__, __GFORTRAN__, __SFORT__. Line numbers stay those of the file. Not variadic macros (traditional cpp has none) or macro calls spanning lines. A `#` line in a file not preprocessed is an error | preprocessor, preprocessor_defaults, cpp_without_option, cpp_unterminated_if, cpp_else_without_if, cpp_endif_without_if, cpp_else_after_else, cpp_elif_after_else, cpp_error, cpp_invalid_directive, cpp_if_no_expression, cpp_division_by_zero, cpp_missing_paren, cpp_macro_too_few_args, cpp_macro_too_many_args, cpp_macro_args_unterminated, cpp_variadic, cpp_include_missing, cpp_include_syntax, cpp_define_no_name, cpp_define_number, cpp_bad_number, cpp_fortran_include_directive |
| INCLUDE lines | F90 | ✅ | Nested; looked for beside the including file, then beside the main source file (as gfortran does), then in the current directory; messages name the included file and line | include_lines, include_missing, include_compile_error, include_runtime_error, include_cycle, include_after_error |
| Implicit typing, IMPLICIT statements | F77 or earlier | 🟡 | `--implicit-typing` gives the default rule (I-N INTEGER, otherwise REAL) to scopes without IMPLICIT NONE. An IMPLICIT statement (`IMPLICIT DOUBLE PRECISION (A-H, O-Z)`, with INTEGER, REAL, DOUBLE PRECISION, COMPLEX, DOUBLE COMPLEX and LOGICAL of any kind sfort has, `(k)` or `*n`) gives its scope, and those inside it, implicit typing with those letters' types, even without `--implicit-typing`. Not IMPLICIT CHARACTER or TYPE | implicit_typing, implicit_dummy_legacy, f77_implicit, implicit_with_none, implicit_letter_twice, implicit_character, implicit_after_declaration, implicit_range_order, implicit_derived_type |
| `IMPLICIT NONE` | F90 | ✅ | The default: every scope is IMPLICIT NONE unless `--implicit-typing` is given | syntax_forms |
| `IMPLICIT NONE (TYPE, EXTERNAL)` | F2018 | ✅ | `()` and `(TYPE)` mean IMPLICIT NONE; with `(EXTERNAL)` an external procedure must be declared (EXTERNAL, its type, or an interface block) before it is called, as in gfortran | implicit_none_list, implicit_none_external_typed, implicit_none_external_undeclared, implicit_none_empty_list, implicit_none_bad_spec |
| DIMENSION statement | F77 or earlier | ✅ |  | attribute_statements |
| CHARACTER literals continued across lines | Mixed | ✅ | Free form | feature_char_continued |
| Empty or comment-only source files | N/A | 🟡 | Allowed among the files of a program; a program with no main program is an error, since sfort runs it | no_main_program |
| One-word keywords (`ENDIF`, `ELSEIF`, `SELECTCASE`, `DOUBLEPRECISION`, ...) | Mixed | ✅ |  | feature_one_word |
| BOZ literal constants | F90; F2003; F2008; F2023 | ✅ | `b'..'`, `o'..'` and `z'..'` (either quote) as DATA values for INTEGER variables (F90), the value assigned to or initializing an INTEGER or REAL variable, named constant or component and items of INTEGER and REAL array constructors (F2023, as INT or REAL of the target's kind, so a REAL takes the bits; checked with ifx), arguments of INT, REAL, DBLE and CMPLX (F2003) and of IAND, IOR, IEOR, BGE, BGT, BLE, BLT, DSHIFTL, DSHIFTR and MERGE_BITS (F2008, taking the kind of the other argument), with their bits as the value, cut or padded on the left. As in gfortran by default, the nonstandard `x'..'` and `'..'z` forms are errors. gfortran's range errors for BOZ values that are a REAL(8) Infinity are not reproduced | boz_constants, boz_module_data, boz_bit_intrinsics, boz_assign, boz_output, boz_initializer, boz_bit_intrinsic, boz_data_real, boz_bad_digit, boz_empty, boz_kind, boz_both_args, boz_shift_arg, boz_bit_real, boz_x_prefix, boz_postfix, boz_f2023, boz_expression, boz_untyped_constructor |
| `ENDFILE` and `FLUSH` statements | Mixed | ✅ |  | feature_endfile_flush |
| Named IF, SELECT CASE, BLOCK and ASSOCIATE constructs | Mixed | ✅ |  | named_constructs, block_associate, select_case, if_name_mismatch, if_name_missing_end |
| Case-insensitive names | F90 | ✅ |  | feature_case_names |
| Declarations without `::` | F77 or earlier | ✅ |  | f77_style, feature_decl_no_colons |
| DIMENSION attribute | F90 | ✅ |  | arrays_basic |
| INTENT | F90 | ✅ | Functions may have INTENT(OUT) and INTENT(INOUT) arguments, except PURE and ELEMENTAL ones; a function argument without INTENT is treated as INTENT(IN), unless the function (not a pure one) may change it: then it is passed in and out, as a subroutine's. A derived-type dummy without INTENT that the procedure changes is copied back, also when the procedure was compiled before the call | subroutines, feature_intent_spellings, function_out_arguments, feature_func_intent_out, function_inout_pure, function_out_constant, function_dummy_no_intent, derived_dummy_no_intent |
| PARAMETER attribute and statement | Mixed | ✅ |  | parameters |
| Declaration initialization | F90 | 🟡 | Of derived-type scalars and arrays, including extended types, array components, nested structures and NULL() for ALLOCATABLE and POINTER components; pointers initialized with targets (F2008), data and procedure pointers, a local one associated on the first call. Not supported: arrays of a type with POINTER components (not declarable yet) | initializers, derived_initial_values, feature_derived_init_save, derived_array_initial, derived_init_extended, constructor_null_allocatable, pointer_init_target, pointer_init_array |
| SAVE | F77 or earlier | ✅ | In a recursive procedure, a SAVE variable is shared by all activations | module_variables, external_procedures, recursive_save |
| INTRINSIC and EXTERNAL statements | F77 or earlier | ✅ | INTRINSIC makes a name the intrinsic procedure's in its scoping unit, hiding an entity of the host of that name; an EXTERNAL declaration of a function the unit never refers to is accepted, though the program does not define it (a reference is an error) | intrinsic_stmt_hides_host, external_unreferenced, ext_external_missing |
| VALUE attribute | F2003; arrays F2008 | ✅ | Scalars and arrays (not assumed-size) of intrinsic type (CHARACTER of constant length) and of derived types without ALLOCATABLE or POINTER components, as an attribute or a VALUE statement, also OPTIONAL and in PURE and ELEMENTAL procedures. gfortran does not accept VALUE arrays; their test was checked with ifx | value_dummies, value_arrays, value_len_star, value_intent_out, value_not_dummy, value_array |
| PROTECTED attribute | F2003 | ✅ |  | module_variables |
| CONTIGUOUS attribute | F2008 | ✅ | Attribute and statement, for array pointers (and pointer components) and assumed-shape dummies; a CONTIGUOUS pointer cannot point to a section with a constant stride other than 1, as in gfortran | volatile_contiguous, contiguous_explicit_shape, contiguous_allocatable, contiguous_scalar_pointer, contiguous_strided_target, contiguous_twice, contiguous_assumed_size, contiguous_component |
| VOLATILE attribute | F2003 | ✅ | Attribute and statement, also for variables of a module or the host; not for PARAMETERs, components or in PURE procedures. It has no effect, since the VM always reads variables from their storage | volatile_contiguous, volatile_parameter, volatile_pure_local, volatile_component |
| Statement labels | F77 or earlier | ✅ |  | labels, f77_labels |
| Construct and procedure endings | Mixed | ✅ |  | syntax_forms |
| COMMON blocks | F77 or earlier | 🟡 | Named and blank COMMON of scalars and explicit-shape arrays (the shape in the declaration or the COMMON statement), the same block in several units sharing storage by position, `SAVE /name/`, initial values from BLOCK DATA. Each object must have the same type, and an array the same shape, in every unit; not CHARACTER or derived-type objects | common_scalars, common_arrays, common_array_shapes |
| BLOCK DATA | F77 or earlier | ✅ | Named or unnamed, before or after the main program; DATA gives COMMON objects their initial values. Only specification statements | block_data, block_data_executable |
| DATA statements | F77 or earlier | ✅ | Scalars, arrays, elements, array sections of constant bounds (F90), implied-DO lists; also among executable statements | data_statements, data_late, data_sections |
| EQUIVALENCE | F77 or earlier | 🟡 | Scalars with an element of an array (constant subscripts), an array (its first element) or another scalar of the same type and kind, in programs and procedures; not objects of different types (sfort keeps values typed), arrays with each other, CHARACTER, derived types or module variables | equivalence_scalars, equivalence_element, equivalence_types |
| Unnamed ENUM, BIND(C) enumerators (Fortran 2003) | F2003 | ✅ | Enumerators are INTEGER(C_INT) named constants: 0 for the first without a value, then the previous one plus 1; also in modules and the REPL | enum_bindc, enum, enum_no_bindc, enum_empty, enum_value_no_colons, enum_real_value, enum_overflow, enum_other_statement, enum_assign, enum_array, enum_missing_end, enumerator_outside |
| Named enum types (Fortran 2023) | F2023 | 🟡 | `ENUMERATION TYPE` with PUBLIC/PRIVATE; enumerators are constants of the type with ordinals from 1; the constructor `t(i)`, `==` ... `>=` within one type, INT, HUGE, NEXT and PREVIOUS (with STAT, elemental), SELECT CASE, typed constructors `[t :: ...]`, variables, arrays, components, dummies and results, generic resolution, formatted I/B/O/Z input and output (list-directed is not allowed). Not POINTER or ALLOCATABLE components, array default values of components, array READ items or an array STAT. gfortran and ifx do not support them; the expected outputs were checked with rfortran | enum_types, enum_types_module, enum_types_arrays, enum_types, enum_type_int_assign, enum_type_to_int, enum_type_arith, enum_type_compare_int, enum_type_compare_other, enum_type_list_output, enum_type_list_input, enum_type_kind, enum_type_do, enum_type_case_int, enum_type_name_value, enum_type_ctor_range, enum_type_next_last, enum_type_value, enum_type_end_name, enum_type_empty |
| Source locations in diagnostics | N/A | ✅ | Every message, at compile or run time, gives the file, line and column; with several source files, the right file | runtime_error, compile_error |

## Types and kinds

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| INTEGER kinds 1, 2, 4, 8 | F90 | 🟡 | Kinds 4 and 8 only | integer_ops, kind_mixing, unsupported_int_kinds12 |
| INTEGER kind 16 | F90 | ❌ |  | unsupported_int_kind16 |
| REAL kinds 4 and 8, DOUBLE PRECISION | Mixed | ✅ |  | real_ops, kind_mixing |
| REAL kind 16 (quad precision) | F90 | ❌ | Neither kind 16 nor kind 10 | unsupported_real_kind16, unsupported_real_kind10 |
| Sized types `REAL*8`, `COMPLEX*16`, `INTEGER*4`, `LOGICAL*4` and `DOUBLE COMPLEX` | Extension | ✅ | `TYPE*n` is kind n (COMPLEX*n kind n/2), in declarations, function types and IMPLICIT; sizes of kinds sfort lacks give its usual error | complex_numbers, f77_sized_types, sized_real_3, sized_complex_odd |
| COMPLEX kinds 4 and 8 | F90 | ✅ | COMPLEX(4) is computed in single precision, as by gfortran | complex_numbers, complex_arrays, complex_output |
| Complex part designators `z%re` and `z%im` | F2008 | 🟡 | Of COMPLEX scalars, arrays, elements, sections and components, as values and as assignment targets (each element's part, also in WHERE, FORALL and DO CONCURRENT and through pointers); not yet as input items or as actual arguments of subroutines | complex_part_designators, complex_part_contexts, complex_part_read, complex_part_call_arg, std_complex_part |
| LOGICAL, of kinds 1, 2, 4 and 8 | F77 or earlier; kinds F90 | ✅ | Kinds 1, 2 and 8 (and C_BOOL) as gfortran has them: literals with kinds (`.true._1`), the larger kind for `.and.`, `.or.`, `.eqv.` and `.neqv.` of two kinds, ANY/ALL/PARITY of the mask's kind, the LOGICAL intrinsic, STORAGE_SIZE, TRANSFER and unformatted records of 1, 2 or 8 bytes, generics and arguments matched by kind | logical_ops, logical_kinds, logical_kinds_c_bool, logical_kind_literal_argument, logical_kind_3, logical_literal_kind_3, logical_intrinsic_kind_3, logical_intrinsic_not_logical, logical_kind_argument_mismatch, logical_kind_constructor_mix, logical_kind_assign_integer |
| Intrinsic and overloaded comparisons | Mixed | ✅ |  | logical_ops, generic_operators, feature_overloaded_cmp |
| CHARACTER | F77 or earlier | 🟡 | Kind 1 only | character_basics |
| `SELECTED_INT_KIND`, `SELECTED_REAL_KIND`, `SELECTED_CHAR_KIND`, `KIND`, and kind expressions such as `real(kind(0d0))` | Mixed | 🟡 | SELECTED_CHAR_KIND is missing. SELECTED_REAL_KIND gives gfortran's values, 10 and 16 and the negative ones included, and SELECTED_INT_KIND its 16 (declaring a variable of those kinds is then an error that says so); SELECTED_INT_KIND gives 4, not 1 or 2, for small ranges (sfort has INTEGER kinds 4 and 8 only), with a warning that HUGE, BIT_SIZE and overflow are then those of INTEGER(4). SELECTED_LOGICAL_KIND (F2023) gives gfortran's values | trig_degrees_pi, parameters, selected_kinds, selected_real_kind_quad, selected_real_kind_none, unsupported_selected_char_kind, selected_int_kind_small |
| ISO_FORTRAN_ENV | F2003 | 🟡 | The named constants (`int64`, `real64`, `output_unit`, `iostat_end`, ..., and F2023's `logical8` ... `logical64` and `real16`); COMPILER_VERSION (sfort's, and the compiler that built it) and COMPILER_OPTIONS (sfort's options) | feature_iso_env_consts, iso_env_compiler_version |
| ISO_C_BINDING kinds, characters and C_SIZEOF; BIND(C) | F2003 | ✅ | The kind constants have gfortran's values on the system sfort runs on (C_LONG 4 on Windows, 8 elsewhere); kinds sfort lacks (C_INT8_T, C_SHORT, C_INT128_T, C_LONG_DOUBLE, ...) give their usual error where used; C_BOOL (LOGICAL(1)) works. BIND(C) and BIND(C, NAME=...) on types, module variables and procedures are accepted (they matter only to C code); the backend copies those units as written | iso_c_binding_kinds, iso_c_binding_bind, bind_c_no_module, c_sizeof_two_args, c_sizeof_no_call, bind_not_c, bind_twice, iso_c_binding_no_entity |
| C pointers (C_PTR, C_FUNPTR, C_LOC, C_F_POINTER, C_ASSOCIATED, C_FUNLOC, C_F_PROCPOINTER) and calling C | F2003; descriptors F2018; C_F_POINTER LOWER F2023 | ❌ | A clear error where used; a native module may use them inside, since gfortran compiles it | c_ptr_type, c_loc_call, c_f_pointer_call, c_null_ptr_value |
| IEEE_ARITHMETIC | F2003; F2018 functions | 🟡 | IEEE_VALUE, IEEE_CLASS with the IEEE_CLASS_TYPE constants (including the F2018 SUBNORMAL names) and `==`/`/=`, IEEE_ROUND_TYPE constants, IEEE_IS_NAN, IEEE_IS_FINITE, IEEE_IS_NEGATIVE, IEEE_IS_NORMAL, IEEE_SIGNBIT, IEEE_UNORDERED, IEEE_COPY_SIGN, IEEE_NEXT_AFTER, IEEE_LOGB, IEEE_SCALB, IEEE_REM, IEEE_RINT, IEEE_FMA, IEEE_MAX_NUM, IEEE_MIN_NUM, IEEE_MAX_NUM_MAG, IEEE_MIN_NUM_MAG, F2023's IEEE_MAX, IEEE_MIN, IEEE_MAX_MAG and IEEE_MIN_MAG (which gfortran lacks; checked with ifx), the IEEE_QUIET_* and IEEE_SIGNALING_* comparisons, the IEEE_SUPPORT_* inquiries and IEEE_SELECTED_REAL_KIND, elemental, through ONLY and renames, with gfortran's results. Not the rounding and underflow modes (IEEE_GET/SET_ROUNDING_MODE, ...), IEEE_RINT's ROUND argument, or IEEE_INT and IEEE_REAL (which gfortran also lacks) | ieee_arithmetic, ieee_arithmetic_classes, ieee_arithmetic_elemental, ieee_arithmetic_arrays, ieee_arithmetic_module, ieee, ieee_compare_order, ieee_class_output, ieee_round_write, ieee_only_operator, ieee_class_constructor, ieee_class_int, ieee_value_parameter, ieee_rint_round, ieee_integer_arg, ieee_class_select, ieee_value_class_arg, ieee_kinds_differ, ieee_function_call, ieee_class_assign_int, ieee_without_use, ieee_max_min, unsupported_ieee_rounding_mode |
| IEEE_EXCEPTIONS and IEEE_FEATURES | F2003 | ❌ | Exception flags and halting are not recorded | unsupported_ieee_exceptions |

## Control flow

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| IF, ELSE IF, ELSE, single-line IF | F77 or earlier | ✅ |  | control_if |
| DO with step, DO WHILE, unbounded DO | Mixed | ✅ | Any step, including zero-trip and negative; a zero step is a run-time error | do_loops, feature_do_steps |
| Named loops, EXIT and CYCLE | F90 | ✅ |  | do_loops |
| DO CONCURRENT | F2008; locality F2018; REDUCE F2023 | 🟡 | A type and mask in the header; LOCAL, LOCAL_INIT, SHARED, DEFAULT (NONE) and REDUCE with every operation; iterations in order, as gfortran runs them, so results agree; the standard's restrictions on RETURN, STOP, EXIT, CYCLE, GO TO and impure references. Not LOCAL arrays of derived type, or in a main program LOCAL arrays and CHARACTER variables without constant bounds and length. Runs no faster than DO | do_concurrent, do_concurrent_constructs, do_concurrent_reduce, do_concurrent_local, do_concurrent, do_concurrent_default_none, do_concurrent_default_none_do_variable, do_concurrent_exit, do_concurrent_exit_named, do_concurrent_goto, do_concurrent_impure_elemental, do_concurrent_impure_function, do_concurrent_impure_subroutine, do_concurrent_index_assigned, do_concurrent_index_in_bounds, do_concurrent_index_real, do_concurrent_index_untyped, do_concurrent_local_allocatable, do_concurrent_local_intent_in, do_concurrent_local_undefined, do_concurrent_locality_of_index, do_concurrent_locality_twice, do_concurrent_locality_undeclared, do_concurrent_reduce_type, do_concurrent_return, do_concurrent_stop |
| Labelled DO (`do 10 i = ...`) | F77 or earlier | ✅ | Including loops sharing a terminal statement | f77_labels, labels |
| SELECT CASE | F90 | ✅ | INTEGER, CHARACTER and LOGICAL selectors; overlapping cases are a compile-time error | select_case |
| Conditional expressions `(c ? a : b)` and conditional arguments | F2023 | ✅ | Scalars and arrays (alternatives may differ in shape, and CHARACTER ones in length), nested, in constants; only the chosen alternative is evaluated. Conditional arguments in CALL: variables for INTENT(OUT/INOUT) dummies and `.nil.` for absent OPTIONAL ones. Not of derived type, and `.nil.` only in CALL statements. gfortran 17 has only the scalar expressions (and crashes on some); `--compile` writes them all as IF constructs | cond_expr, cond_expr_arrays_args, cond_expr_type, cond_expr_condition, cond_expr_rank, nil_outside_call |
| BLOCK construct | F2008 | ✅ |  | block_associate |
| EXIT from a named BLOCK, IF, SELECT CASE or ASSOCIATE | F2008 | ✅ | Also from SELECT TYPE; CYCLE needs a DO | named_constructs, block_associate, cycle_named_if, exit_named_if_outside |
| ASSOCIATE | F2003 | ✅ | A name for a variable, an array element or a contiguous section is an alias of it; for a section with strides (such as a row of a matrix) or a substring, a copy made on entry and copied back on leaving, so changes through the array's own name are not seen through it until then | block_associate, associate_part_alias |
| SELECT TYPE | F2003 | ✅ | TYPE IS, CLASS IS, CLASS DEFAULT, intrinsic types for CLASS(*) | abstract_select_type, unlimited_polymorphic |
| SELECT RANK | F2018 | ✅ | RANK (n), RANK (*) and RANK DEFAULT, an associate name, construct names; in each block the selector has that rank (a scalar for RANK (0)) | assumed_rank, select_rank, select_rank_selector, select_rank_twice, select_rank_range, select_rank_intent_in |
| GOTO | F77 or earlier | ✅ | A branch into a block from outside it is an error | labels |
| Computed GOTO | F77 or earlier | ✅ |  | labels |
| Assigned GOTO, arithmetic IF | F77 or earlier | 🟡 | Arithmetic IF; not ASSIGN or assigned GO TO | feature_arith_if, unsupported_assigned_goto |
| STOP with a code | Mixed | ✅ |  | stop_code, stop_message |
| ERROR STOP | F2008 | ✅ |  | error_stop_code |
| STOP and ERROR STOP with QUIET= | F2018 | ✅ | Nothing written; the exit status kept | stop_quiet, stop_quiet_code, stop_quiet_false, stop_quiet_not_logical |
| PAUSE | F77 or earlier; deleted in F95 | ✅ | As in gfortran: the code and a prompt on standard error, then a line of input; `go` resumes, other input or its end ends the program with status 0. An error with `-std=f95` and later | pause_statement, pause_f95 |

## Arrays

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| Explicit-shape arrays, ranks 1–15 | Mixed | ✅ | Dummy arrays of derived type too, with constant lower bounds, when the actual argument has the declared shape (an error otherwise: sequence association of arrays of derived type is not supported yet) | arrays_basic, arrays_rank3, derived_explicit_shape_dummy, derived_explicit_shape_mismatch |
| RANK clause, `real, rank(2), allocatable :: a` | F2023 | ✅ | For ALLOCATABLE, POINTER and assumed-shape arrays; the rank a literal or a named constant (with a literal value) of the unit or a host; RANK(0) a scalar | rank_clause, rank_clause_dimension, rank_clause_unknown, rank_clause_too_big |
| Array bounds as arrays, `a(lo:hi)` with rank-1 `lo` and `hi` | F2023 | 🟡 | In declarations, when the bound arrays' sizes are known at compile time (constructors, explicit-shape arrays), and in ALLOCATE; not from dummy arrays in a declaration, and not in pointer bounds remapping. `--compile` cannot write them yet | array_bounds_f2023, array_bounds_dummy, array_bounds_allocate_rank |
| Multiple subscripts, `a(@v)` and `a(@lo:hi)` | F2023 | ✅ | With other subscripts, as values and variables, from variables, constructors and other expressions (evaluated for each subscript); several `@` need sizes known at compile time. Checked with rfortran; `--compile` writes those of variables and constructors | multiple_subscripts, multiple_subscripts_expr, multiple_subscript_count, multiple_subscript_scalar, multiple_subscript_alone, multiple_subscript_unknown_sizes, multiple_subscript_rank |
| Explicit lower bounds | F77 or earlier | ✅ |  | arrays_basic |
| Assumed-shape dummies `x(:)` | F90 | ✅ |  | allocatable_components, character_arrays |
| Assumed-rank dummies `x(..)` | F2018 | 🟡 | Of intrinsic types, taking scalars (copied back when not INTENT(IN); for INTENT(OUT) the actual need not be defined) and arrays of any rank; RANK, SIZE, SHAPE, the bounds and other inquiries of them, SELECT RANK, passing them on. Not ALLOCATABLE or POINTER ones, or of derived type | assumed_rank, select_rank, assumed_rank_subscript, assumed_rank_assign, assumed_rank_pass, assumed_rank_local, assumed_rank_out_scalar |
| Assumed-size dummies `x(*)` | F77 or earlier | ✅ | A dummy that needs more elements than the actual has is a run-time error | feature_assumed_size |
| Array element actuals for array dummies (sequence association) | F77 or earlier | ✅ |  | external_procedures, f77_style, feature_assumed_size |
| TRANSFER | F90 | 🟡 | INTEGER, REAL, COMPLEX, LOGICAL and CHARACTER sources and molds of every kind sfort has, scalar and array, with SIZE; the bytes are those of compiled code (gfortran's layout). Not derived types | transfer, transfer_negative_size, unsupported_transfer_derived |
| Automatic arrays `w(n)` | F90 | ✅ | Of derived type too | functions_more, derived_explicit_shape_dummy |
| Array constructors and implied-DO | F90 | ✅ | A CHARACTER type-spec's length may be any INTEGER expression, `[character(len=len(v)) :: v, '']` | arrays_constructors, constructor_char_len_runtime |
| Typed and empty constructors | F2003 | ✅ |  | arrays_constructors |
| Sections with constant bounds | F90 | ✅ |  | arrays_basic |
| Sections with runtime bounds | F90 | ✅ |  | arrays_basic |
| Vector subscripts | F90 | ✅ |  | arrays_basic |
| Whole-array arithmetic and elemental intrinsics | F90 | ✅ | REAL array expressions and reductions run as vector loops | arrays_basic, vector_loops |
| WHERE, ELSEWHERE, nested WHERE | Mixed | ✅ | Masked ELSEWHERE and nested WHERE constructs and statements, each under its enclosing control mask | array_features, nested_where, arrayf_where_statement |
| FORALL | F95 | 🟡 | Statements and constructs, masks, strides, nesting; an assignment whose right side and mask read its target only where the same index values assign it, as in `x(i)%c = f(x(i)%c)` or `x(:, i) = c * x(:, i) + y`; not an assignment to a section whose right side reads what other index values assign (`a(:, i) = a(:, i - 1)`), or a WHERE inside whose masks or values use the arrays it assigns (one that does not runs as DO loops) | forall, feature_forall, forall_own_element, forall_own_slab, forall_dependent_section, forall_where_inside, forall_bounds_use_index, forall_where |
| Empty arrays | F90 | ✅ |  | arrays_edge, feature_empty_arrays |
| `SIZE`, `SHAPE`, `LBOUND`, `UBOUND` | F90 | ✅ |  | arrays_intrinsics |

## ALLOCATABLE and POINTER

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| ALLOCATABLE arrays with runtime bounds | F90 | ✅ |  | arrays_allocatable |
| ALLOCATABLE dummy arguments | F2003 | ✅ | An INTENT(IN) argument (or its component) may be passed to one without INTENT | allocatable_components, class_arrays2, optional_allocatable, intent_in_to_allocatable_dummy |
| ALLOCATABLE function results | F2003 | ✅ |  | feature_alloc_result |
| ALLOCATABLE scalars | F2003 | ✅ | Of derived and intrinsic type: variables, dummy arguments and function results | allocatable_scalars_dt, alloc_scalars, alloc_scalar_args, alloc_scalar_results, alloc_scalar_twice, alloc_scalar_unallocated, alloc_scalar_deallocate, alloc_scalar_actual, alloc_scalar_array_actual, alloc_scalar_result_unset, allocate_source_alloc_scalar |
| Reallocation on assignment | F2003 | ✅ |  | arrays_allocatable |
| MOVE_ALLOC | F2003; STAT/ERRMSG F2018 | ✅ | Arrays and ALLOCATABLE scalars; STAT= is 0 and ERRMSG= is unchanged, since it cannot fail | allocatable_components, alloc_scalars, alloc_typed, move_alloc_scalar_array, move_alloc_array_struct_components |
| ALLOCATE with SOURCE=, MOLD=, STAT=, ERRMSG= | Mixed | 🟡 | SOURCE= and STAT=, also for scalar pointers and pointer components; MOLD= for arrays, intrinsic scalars and objects of derived type, polymorphic ones (of the mold's dynamic type) included, not CLASS arrays; SOURCE= or MOLD= without bounds gives an array its shape; ERRMSG= with gfortran's messages | allocatable_scalars_dt, arrays_allocatable, alloc_typed, alloc_source_and_mold, alloc_mold_rank, allocate_mold_derived, allocate_mold_wrong_type, allocate_mold_polymorphic, allocate_mold_incompatible, allocate_source_scalar_pointer |
| Typed ALLOCATE (`allocate(character(len=5) :: s)`) | F2003 | ✅ | With a derived type (`allocate (circle :: s)`) or an intrinsic one, which must be the object's type; CHARACTER gives a deferred-length scalar or array its length | type_extension, alloc_typed, alloc_typed_mismatch, alloc_deferred_no_length |
| DEALLOCATE | F90 | ✅ |  | arrays_allocatable |
| POINTER association with TARGET | Mixed | 🟡 | To contiguous sections only (empty ones too), and only to derived-type objects allocated through pointers | pointers, pointer_empty_section, unsupported_strided_ptr, unsupported_poly_ptr_obj |
| NULLIFY, `NULL()`, ASSOCIATED with one or two arguments | Mixed | ✅ |  | pointers |
| ALLOCATE of a POINTER | F90 | ✅ |  | pointers, linked_structures |
| Pointer bounds remapping | F2003 | 🟡 | Lower bounds, `p(0:) => a`, and remapping, `p(1:2, 1:3) => a`, for pointers to intrinsic types; a remapped target of rank 1 (a whole array or a contiguous section). Not pointers to derived types, or remapping a target of higher rank | pointer_bounds, pointer_bounds_too_many, pointer_bounds_mixed, pointer_bounds_count |
| CHARACTER and derived-type pointers | F90 | 🟡 | CHARACTER pointers; pointers to derived types for linked structures; arrays of pointers to derived types (`type(t), pointer :: p(:)`), variables and dummy arguments, ALLOCATEd or pointing to arrays, contiguous sections and ALLOCATABLE components of structures, for types without ALLOCATABLE or POINTER components; scalar pointers to a type with ALLOCATABLE components pointing to elements of one rank-1 array (`p => a(i)`); not other scalar pointers to derived-type variables | feature_char_ptr, linked_structures, pointer_struct_array, dtptr_array, pointer_into_array_allocatable_components, pointer_into_two_arrays, pointer_struct_array_dummy |
| POINTER function results | F90 | 🟡 | Arrays of intrinsic type: the result is a copy, so `p => f(x)` gives `p` the values (as in `nrutil`'s `reallocate`), and `r => t` in the function copies `t`; `r => null()` returns a disassociated result. Not scalars or derived types, and the result does not alias its target | pointer_function_result, pointer_result_associate |

## CHARACTER

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| Fixed-length scalars, concatenation, comparison | F77 or earlier | ✅ |  | character_basics |
| Substrings | F77 or earlier | ✅ |  | character_basics, substring_constant |
| Deferred-length `character(len=:), allocatable` scalars | F2003 | ✅ | Also as dummy arguments (INTENT(OUT) deallocates on entry; the actual argument must be such a variable) | character_basics, alloc_char_scalar_dummy, alloc_char_scalar_dummy_fixed |
| Deferred-length CHARACTER arrays | F2003 | ✅ | Assignment allocates them, and so does ALLOCATE with a type-spec (which gives the elements a length a later assignment may change); an element or section assigned takes the array's length (padded or cut). Also as components, `character(len=:), allocatable :: columns(:)` | feature_deferred_char_arr2, alloc_typed, deferred_char_array_elements, deferred_char_array_component, allocate_typespec_deferred_length |
| Automatic CHARACTER lengths `character(len=n)` | F90 | ✅ |  | character_basics |
| Lengths of entities, `character a*2, b(3)*5` | F77 or earlier | ✅ | Different lengths in one declaration, also for components; not mixed with `*(*)` or `:` | char_entity_lengths |
| Fixed-length CHARACTER arrays | F77 or earlier | ✅ |  | character_arrays |
| CHARACTER functions | F77 or earlier | ✅ |  | function_prefixes, character_arrays |
| String intrinsics | Mixed | ✅ |  | character_basics, feature_string_intrinsics2 |
| `SPLIT` and `TOKENIZE` | F2023 | ✅ | Both forms of TOKENIZE (tokens and separators, or first and last positions), into ALLOCATABLE arrays; a POS out of range is a run-time error. gfortran 17 has only SPLIT; TOKENIZE was checked with rfortran, and `--compile` supplies it in a generated module | split_intrinsic, tokenize_intrinsic, split_pos_range, split_pos_not_integer, tokenize_not_allocatable, tokenize_fixed_length, tokenize_mixed_forms |
| Character codes | Mixed | ✅ |  | feature_char_codes |
| `LGE`, `LGT`, `LLE`, `LLT` | F77 or earlier | ✅ |  | character_basics |

## Derived types

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| Scalar components and default initialization | Mixed | ✅ |  | derived_types |
| Structure constructors, including keyword components | Mixed | ✅ |  | struct_constructors |
| Derived array constructors with scalar and array-valued items | Mixed | 🟡 | In assignments to rank-1 arrays (with a type-spec too, `[t ::]` and `[t :: t(1), ...]`, and appending, `x = [x, t(k)]`), as procedure arguments, in output, and as arguments of SIZE, SHAPE, LBOUND and UBOUND; not elsewhere in expressions | feature_derived_ctor_arr, derived_array_constructor_arg, derived_typed_constructor, derived_constructor_inquiry, constructor_implied_do_variable, component_two_ranked_parts |
| Array, ALLOCATABLE and POINTER components | Mixed | ✅ | Array function results of a type with ALLOCATABLE components of intrinsic type too (explicit-shape or ALLOCATABLE; not with POINTER components or ALLOCATABLE components of derived type) | allocatable_components, pointers, array_result_allocatable_components, result_alloc_component_derived |
| Recursive derived types (linked lists, trees) | Mixed | ✅ |  | linked_structures, final_recursive |
| Nested derived-type components | F90 | ✅ |  | derived_types |
| Components that are arrays of a derived type, fixed or ALLOCATABLE | Mixed | ✅ | Also in arrays of structures, each element with its own array, two levels deep, joined by an implied DO in an array constructor, `[(a(i)%x, i = 1, n)]`; sections `a(2:5)` of a rank-1 array as values (assigned, INTENT(IN) arguments, in PACK and SIZE); not sections as targets or of components such as a(2:3)%x | derived_types, feature_comp_array_of_type, alloc_comp_derived, alloc_comp_ragged, alloc_comp_ragged_copy, alloc_comp_module, ragged_section, ragged_three_levels, intent_out_array_struct_components, array_constructor_struct_alloc_components, implied_do_allocatable_components, struct_section_values |
| Scalar polymorphic ALLOCATABLE components | F2003 | ✅ |  | feature_poly_alloc_comp |
| Scalar polymorphic POINTER components | F2003 | 🟡 | Pointing to objects allocated through pointers; not to variables | polymorphic_list, unsupported_poly_ptr_comp |
| Nonpolymorphic ALLOCATABLE scalar and deferred-length CHARACTER components | F2003 | ✅ | Of derived type, deferred-length CHARACTER and other intrinsic types (assignment, ALLOCATE, ALLOCATED, MOVE_ALLOC, constructors, structure assignment, dummies, results); also in arrays of structures, one element at a time as for ALLOCATABLE array components | allocatable_components2, alloc_scalar_components, alloc_component_from_unallocated, alloc_scalar_component_default, alloc_scalar_component_unallocated, alloc_scalar_components_array, alloc_scalar_components_array_types, alloc_scalar_components_array_args, alloc_scalar_component_element_args, alloc_scalar_component_element_unallocated |
| Arrays of derived type, including elements as procedure arguments and in type-bound calls | Mixed | 🟡 | Type-bound calls on elements, and on arrays and sections (`d%to_str()`, `call d%bump(1)`) when the procedure is ELEMENTAL; not non-elemental procedures on arrays, CLASS arrays as the object, or sections given to an ELEMENTAL subroutine. ALLOCATABLE dummy arrays of derived type; `(x)` passes a copy; a parenthesized structure `(x)` is its value | derived_types, feature_tbp_array_elem, alloc_derived_dummy, paren_derived, elemental_binding_array, tbp_array_object, struct_parenthesized |
| PRIVATE components and access checking | Mixed | ✅ | Also a PRIVATE statement among the components; objects with PRIVATE components cannot be I/O items outside the module, as in gfortran | private_components, feature_private_comp, private_component_read, private_component_constructor, private_component_io |
| Type-bound procedures | F2003 | ✅ | PASS, PASS(arg) and NOPASS | type_bound, type_bound2 |
| Scalar dynamic binding dispatch | F2003 | ✅ |  | dynamic_dispatch |
| Generic type-bound procedures, operators and assignment (`generic ::`) | F2003 | ✅ | An actual argument may itself reference a generic binding (`call d%put(d%getl("a"))`) | tbp_generic_copies, generic_binding_generic_argument |
| FINAL procedures | F2003 | 🟡 | As gfortran: on DEALLOCATE, on return, at the end of a BLOCK, for INTENT(OUT), on assignment and for function results; not for function results in specification expressions | final_events, final_components, final_recursive |
| Defined operators | F90 | ✅ | Also intrinsic operators given a meaning for intrinsic types they do not apply to, such as `+` of CHARACTER values | generic_operators, defined_operator_character |
| Defined assignment (`interface assignment(=)`) | F90 | ✅ |  | generic_operators |
| Functions declared with a derived-type prefix (`type(t) function f()`) | F90 | ✅ |  | function_prefixes |
| Output of a whole derived object (`print *, obj`) | F90 | ✅ | Also sections of arrays of structures, in output and input | struct_array_io, io_struct_sections_out, io_struct_sections_in |
| Default input of a scalar derived object | F90 | ✅ |  | feature_default_input_derived |
| Derived-type named constants, SAVE and initialized objects | F90 | 🟡 | Scalars and arrays (PARAMETER tables of constructors, one constructor for every element), including extended types, array components, nested structures and NULL() for ALLOCATABLE and POINTER components. Default values of array components, `real :: r(3) = [1., 2., 3.]`. Not supported: arrays of a type with POINTER components (not declarable yet) | derived_initial_values, feature_derived_param, feature_derived_init_save, dt_parameter_assign, derived_array_initial, derived_array_initial_save, derived_parameter_array_assign, derived_init_extended, constructor_null_allocatable, component_array_defaults |
| Type extension (EXTENDS) | F2003 | ✅ |  | type_extension |
| Derived types without components | F95 | ✅ | Constructors, assignment, extension, type-bound procedures and polymorphism; as I/O items they give no values, and their STORAGE_SIZE is 0 | empty_types, empty_types_io, empty_type_polymorphic |
| TYPEOF declarations | F2023 | ✅ | `typeof(x)` of a variable or named constant of the unit, a host, a BLOCK's host or a module, with its kind and length (deferred stays deferred); not of a data-ref other than a name. gfortran does not have it; `--compile` writes the type spec (of a USE-associated CHARACTER entity, only for a constant or deferred length), also in units it copies as written | typeof_classof, typeof_local, typeof_undeclared, typeof_self, typeof_expression, typeof_procedure |
| CLASSOF declarations | F2023 | ✅ | `classof(x)` for x of derived type, as `class(t)` | typeof_classof, typeof_local, classof_intrinsic |
| CLASS(*) | F2003 | ✅ |  | unlimited_polymorphic |
| Scalar polymorphic POINTER objects | F2003 | 🟡 | Pointing to objects allocated through pointers; not to variables | polymorphic_list, unsupported_poly_ptr_obj |
| Scalar polymorphic ALLOCATABLE objects | F2003; MOLD F2008 | 🟡 | Not MOLD= | dynamic_dispatch, allocate_mold_polymorphic, allocate_mold_incompatible |
| Polymorphic ALLOCATABLE arrays and CLASS(*) ALLOCATABLE objects | F2003; MOLD F2008; assumed rank F2018 | 🟡 | Rank 1 only; not arrays of CLASS(*) | class_arrays, class_arrays2, unsupported_class_rank2 |
| ABSTRACT types and DEFERRED bindings | F2003 | ✅ |  | abstract_select_type, abstract_empty_parent |
| Parameterized derived types | F2003 | 🟡 | KIND and LEN parameters with constant values (defaults, keywords, inquiries such as `x%n`) in variables, arrays, components and dummies; structure constructors `t(8, 3)(...)`; dummy arguments with assumed LEN parameters (`type(t(8, *))`), whose components take their shapes and lengths from the actual argument; local variables and arrays of procedures with LEN values known only at run time (`type(t(8, n))`). Not yet: deferred parameters (`:`) with ALLOCATE, type-bound procedures, extension. `--compile` writes each constant instance as a derived type of its own (procedures with assumed parameters are copied as written) | pdt_basic, pdt_kinds, pdt_constructors, pdt_assumed, pdt_assumed_chars, pdt_no_default, pdt_too_many_params, pdt_unknown_param, pdt_param_undeclared, kind_attribute_outside_type, pdt_assumed_local, pdt_assign_param, pdt_assign_assumed_param, pdt_kind_assumed, pdt_ctor_too_many, pdt_wrong_instance, pdt_default_len_component, unsupported_pdt_deferred, pdt_runtime_locals, pdt_runtime_arrays, pdt_runtime_in_main, pdt_runtime_save, pdt_runtime_kind |
| Procedure-pointer components | F2003 | 🟡 | PASS (the default) and NOPASS; not PASS(name) | procedure_pointer_components, unsupported_ppc_pass_name |

## Procedures

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| Internal and module procedures | F90 | ✅ |  | functions_modules, internal_procedures |
| External procedures, compiled separately | F77 or earlier | 🟡 | External procedures work, but all files are given to sfort together; there is no separate compilation | external_procedures, three_files |
| Modules or procedures after the main program in the same file | Mixed | 🟡 | External procedures may come after the main program; modules must come before it | external_procedures, unsupported_module_after_program |
| Calls without an argument list (`call s`, `subroutine s`) | F77 or earlier | ✅ |  | feature_call_no_args |
| Named (keyword) arguments | F90 | ✅ |  | subroutines |
| OPTIONAL and PRESENT | F90 | ✅ |  | optional_args, optional_allocatable, optional_derived, elemental_optional |
| PURE and ELEMENTAL | Mixed | 🟡 | RECURSIVE ELEMENTAL procedures (F2018). ELEMENTAL subroutines take arrays of rank 1 only (array expressions, CHARACTER ones too, and absent OPTIONAL arrays among them); elemental functions in array expressions take OPTIONAL dummy arrays of the caller, absent or not. Elemental procedures of derived type take arrays of structures, their sections of rank 1 and their components, and scalar structures | elemental_subroutines, elemental_call_character_expression, impure_elemental, elemental_derived_args, elemental_derived_results, elemental_struct_sections, elemental_scalar_struct, elemental_component_struct, elemental_vector_subscript_struct, elemental_rank2_struct_section, elemental_results_expr_args, unsupported_elemental_rank2, elemental_optional_array_arg, recursive_elemental, recursive_elemental_f2008 |
| SIMPLE procedures | F2023 | ✅ | Pure, calling only simple procedures (intrinsics included), and using no variables of the host or a module; `--compile` writes PURE | simple_procedures, simple_module_variable, simple_host_variable, simple_calls_pure, simple_impure |
| RECURSIVE | F90 | ✅ | A procedure that calls itself directly without RECURSIVE is a compile-time error, as in gfortran; one on a cycle of calls through other procedures is made RECURSIVE, as Fortran 2018 makes procedures by default | recursion, implicit_recursion, function_recurse |
| Internal procedures with host association | F90 | ✅ |  | internal_procedures, internal_procedures2 |
| Generic interfaces | F90 | ✅ | A module may extend a generic name or operator it imports; a generic may extend an intrinsic such as REPEAT or ALLOCATED (also called with arrays, where the intrinsic applies, inside its module); a call may omit OPTIONAL arguments of derived type; a matching nonelemental specific is chosen over an elemental one; generics in specification expressions (bounds of automatic arrays, dummies and results) ; a generic with the name of a derived type (user-defined constructors); specifics whose derived-type dummy has a POINTER component of derived type | generic_interfaces, generic_type_constructor, public_undefined_operator, generic_optional_derived_dummy, generic_extends_intrinsic_arrays, generic_nonelemental_first, generic_in_declaration_bound, generic_in_dummy_bounds, paren_struct_defined_plus, generic_extend_imported, generic_extends_intrinsic, generic_pointer_component_dummy |
| Interface blocks for external procedures | F90 | ✅ | Function interface bodies with any type prefix, keyword selectors included (`integer(kind=8) function f(i)`) | external_procedures, function_prefix_kind_keyword |
| Dummy procedures | F77 or earlier | 🟡 | With implicit interfaces (EXTERNAL) too, and passed on through them. Not intrinsic procedures as actual arguments | procedure_arguments, implicit_dummy_procedures, implicit_procedure_argument, unsupported_intrinsic_actual |
| Procedure pointers | F2003 | 🟡 | Not as function results | procedure_pointers |
| ENTRY statements | F77 or earlier | ❌ |  | unsupported_entry |
| Statement functions | F77 or earlier | 🟡 | `f(x, y) = expr` after the declarations; each reference is the expression with the arguments, which must have the dummies' types, converted to the function's type; references to earlier statement functions; in programs and procedures, and their internal procedures. Not CHARACTER statement functions | f77_statement_functions, stmt_function_argument_type, stmt_function_argument_count, stmt_function_recursive, stmt_function_character, stmt_function_no_type |

## Modules

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| USE, ONLY, renaming, PUBLIC and PRIVATE | F90 | ✅ |  | module_access |
| Separate compilation with `.rmod` interfaces | F90 | ➖ | sfort compiles all the files of a program together |  |
| Submodules | F2008 | ✅ | Separate module procedures (MODULE PROCEDURE, or a full MODULE FUNCTION or SUBROUTINE), nested submodules, submodules in other files or after the main program, and a submodule that uses a module which uses its ancestor. A submodule's own declarations cannot use such a module yet (its procedures can) | submodules, submodule_cycle, submodule_files, submodule_no_ancestor, submodule_no_parent, submodule_no_interface, submodule_private, submodule_undefined_procedure, end_procedure_mismatch, end_submodule_mismatch |

## Input and output

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| List-directed output | F77 or earlier | ✅ | Exactly as gfortran lays it out | list_directed |
| Formatted output: A, I, F, L, X, `/`, `:`, I0, F0.d | Mixed | ✅ |  | formatted_output |
| E, ES, EN, D and G edit descriptors, including Ew.dEe, G0 and G0.d | Mixed | ✅ |  | formatted_output, feature_format_e |
| B, O, Z edit descriptors | F90 | ✅ |  | formatted_output |
| AT edit descriptor | F2023 | ✅ | Output only, as the standard says; checked with ifx and rfortran. `--compile` writes A with each item meeting AT trimmed (arrays through a packed temporary), for constant formats; not yet when a format mixes AT with A or G and has array items | at_edit, at_edit_width, at_edit_input |
| LZ, LZS and LZP edit descriptors, and LEADING_ZERO= | F2023 | 🟡 | The edit descriptors and the LEADING_ZERO= specifier of OPEN, WRITE and INQUIRE, for REAL F, E, D and G output; not COMPLEX output | leading_zero_edits, leading_zero_specifier |
| Connection modes DECIMAL=, SIGN=, ROUND=, DELIM=, PAD=, BLANK= | F2003 | ✅ | In OPEN (for the unit), READ and WRITE (for the statement, as each allows), reported by INQUIRE (UNDEFINED for an unconnected or unformatted unit); formatted and list-directed output, formatted and list-directed input (DECIMAL="COMMA" with ";" separators; with DECIMAL="POINT" a ";" by itself after the first item is a null value, as in gfortran), PAD="NO" as the end-of-record condition; values in variables are checked when the statement runs | io_modes_output, io_modes_input, list_input_semicolon, io_modes_units, open_mode_specifiers, io_mode_bad_value, io_mode_runtime_value, io_mode_open_value, io_mode_blank_in_write, io_mode_sign_in_read, io_mode_unformatted, io_mode_not_character, io_mode_unformatted_open |
| T, TL, TR, SP, SS, S, BN, BZ, kP edit descriptors | F77 or earlier | ✅ |  | formatted_output |
| Format reversion | F77 or earlier | ✅ |  | formatted_output |
| DC decimal comma; RU, RD, RZ, RN, RC, RP rounding modes | F2003 | ✅ |  | feature_format_rounding |
| FORMAT statements | F77 or earlier | ✅ | Referred to by label from PRINT, WRITE and READ, before or after the reference; not Hollerith constants (nH) in FORMAT statements, though format strings may have them | format_statements, format_missing_label, format_host_label, format_hollerith, hollerith_format_string |
| Nonadvancing output | F90 | ✅ |  | nonadvancing_x |
| Nonadvancing input | F90 | ✅ |  | nonadvancing_read, nonadvancing_read2, feature_nonadv_input |
| Internal WRITE to a CHARACTER variable | Mixed | ✅ |  | character_internal_io |
| List-directed READ | Mixed | ✅ |  | read_list |
| Formatted READ | Mixed | ✅ |  | read_formatted |
| OPEN, CLOSE, REWIND, BACKSPACE for sequential formatted files | F77 or earlier; POSITION F90; IOMSG F2003; NEWUNIT F2008 | 🟡 | ERR= on these statements and INQUIRE; RECL= with FILE=; the connection modes (DECIMAL=, DELIM=, PAD=, ...); not ENCODING=, ASYNCHRONOUS= and other OPEN specifiers | file_io, io_messages, io_err_label, open_recl, open_mode_specifiers, unsupported_open_specs |
| List-directed WRITE to a file, and WRITE to unit 0 (standard error) | F77 or earlier | ✅ |  | file_io |
| INQUIRE | F77 or earlier; ACTION F90; IOMSG F2003 | ✅ | EXIST=, OPENED=, NUMBER=, NAME=, ACTION=, FORM=, ACCESS=, POSITION=, READ=, WRITE=, READWRITE=, SEQUENTIAL=, DIRECT=, FORMATTED=, UNFORMATTED=, STREAM=, SIZE=, POS=, RECL= | file_io, inquire_specifiers |
| Unformatted stream access | F2003 | ✅ | Files as gfortran writes them | unformatted_io, feature_stream |
| Unformatted sequential and direct access | F77 or earlier | 🟡 | Sequential, with records laid out as gfortran writes them; not direct access | unformatted_io, feature_unformatted, unformatted_record_short, direct_access_open |
| NAMELIST | Mixed | 🟡 | NAMELIST statements (groups extended by later ones); WRITE and READ with NML= or the group as the format, on units, with IOSTAT=, DELIM= and DECIMAL=; output laid out as gfortran writes it (repeat counts, line breaks); input by name in any order, with elements, sections, components (p%c), repeat counts, null values, comments, and other groups skipped. Objects: variables of intrinsic types (scalars and arrays) and structures (their components by name). Not arrays of derived type, POINTERs, internal-file WRITE, or a substring of a CHARACTER object in input | namelist_basic, namelist_output, namelist_lines, namelist_breaks, namelist_input, namelist_not_group, namelist_with_items, namelist_undeclared, namelist_array_of_types, namelist_after_executable, namelist_unknown_object, namelist_too_many_values, namelist_missing_group |
| Defined derived-type I/O | F2003 | ❌ |  | unsupported_dtio |

## Intrinsic procedures

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| Elemental math: `SQRT`, `EXP`, `LOG`, `LOG10`, trigonometric and hyperbolic functions | F77 or earlier | ✅ |  | real_ops |
| Inverse hyperbolic functions `ASINH`, `ACOSH`, `ATANH` | F2008 | 🟡 | REAL arguments; not COMPLEX | intrinsics_math2008, asinh_complex |
| Degree and half-revolution trigonometry (`SIND`, `ACOSD`, `ATAN2D`, `SINPI`, `ATAN2PI`, ...) and `ATAN(Y, X)` | Mixed | ✅ | All fourteen (F2023), with `ATAND(Y, X)` and `ATANPI(Y, X)`, elemental, REAL of both kinds; values correctly rounded, at run time too (computed in extended precision, quadruple near ties, where gfortran's run-time values can differ in the last bit: `asind(0.5d0)` is 30.000000000000004), and constant arguments folded as gfortran folds them; `-DSFORT_LIBM_PI` builds sfort with gfortran's intrinsics instead | real_ops, trig_degrees_pi, sind_complex |
| `ABS`, `MOD`, `MODULO`, `MIN`, `MAX`, `INT`, `NINT`, `REAL`, `DBLE`, `FLOOR`, `CEILING` | Mixed | ✅ |  | integer_ops, real_ops |
| `AINT`, `ANINT`, and `INT` with a KIND argument | Mixed | ✅ |  | feature_aint_int_kind |
| `SIGN`, `DIM`, `DPROD` | F77 or earlier | ✅ |  | real_ops, feature_sign_dim_dprod, intrinsics_model, dprod_kind |
| `ERF`, `ERFC`, `GAMMA`, `LOG_GAMMA`, `HYPOT` | F2008 | ✅ |  | intrinsics_math2008 |
| Bessel functions `BESSEL_J0`, `BESSEL_J1`, `BESSEL_JN`, `BESSEL_Y0`, `BESSEL_Y1`, `BESSEL_YN` | F2008 | ✅ | The three-argument forms too: gfortran's library values, and for constant arguments its compile-time recurrence | intrinsics_math2008, bessel_three_args, bessel_three_args_constant, bessel_three_args_array |
| `ERFC_SCALED` | F2008 | ✅ |  | intrinsics_math2008 |
| Specific names (`IABS`, `FLOAT`, `DSQRT`, `AMOD`, `ISIGN`, `MAX0`, ...) | F77 or earlier | ✅ | Each accepts only its own argument type, as the standard says | intrinsics_specific, feature_specific_names, specific_name_type |
| `OUT_OF_RANGE` | F2018 | ✅ | INTEGER and REAL values and molds of each kind sfort has, ROUND=, elemental. gfortran 17 gets two cases wrong (REAL(4) values for INTEGER(8) at run time, and constants with ROUND=); sfort gives the standard's answers, as ifx does | out_of_range_intrinsic, out_of_range_gfortran_bugs, out_of_range_round_integer, out_of_range_complex |
| Numeric inquiries (`HUGE`, `TINY`, `EPSILON`, `DIGITS`, `PRECISION`, `RANGE`, ...) | F90 | ✅ | Of array sections too (also `KIND`, `SIZE`, `SHAPE`, the bounds and `LEN`), without reading their elements; of variables in constant expressions (`real(kind(x))`); `LEN` of an unallocated array of known length | inquiry, feature_numeric_inquiry, inquiry_sections, kind_of_variable_in_declaration, len_unallocated_assumed_length |
| Floating-point model (`FRACTION`, `EXPONENT`, `SCALE`, `NEAREST`, `SPACING`, ...) | F90 | ✅ |  | intrinsics_model, feature_fp_model, nearest_zero |
| Bit intrinsics (`BTEST`, `IAND`, `IOR`, `IEOR`, `NOT`, `IBSET`, `IBCLR`, `IBITS`, `ISHFT`) | F90 | ✅ | Also MVBITS. Arguments out of range, such as a shift larger than the bit size, are run-time errors | intrinsics_bits, feature_bits, intrinsic_subroutines2, bits_ishft_range, bits_ibset_range, bits_ibits_range, bits_kinds_differ, mvbits_range |
| `ISHFTC` | F90 | ✅ |  | feature_ishftc, intrinsics_bits |
| `BGE`, `BGT`, `BLE`, `BLT` | F2008 | ✅ |  | feature_bge, intrinsics_bits |
| `POPCNT`, `POPPAR`, `LEADZ`, `TRAILZ`, `DSHIFTL`, `DSHIFTR`, `BIT_SIZE` | Mixed | ✅ |  | feature_popcnt, intrinsics_bits |
| `SHIFTL`, `SHIFTR`, `SHIFTA`, `MASKL`, `MASKR`, `MERGE_BITS` | F2008 | ✅ |  | feature_shifts, intrinsics_bits |
| Reductions (`SUM`, `PRODUCT`, `MAXVAL`, `MINVAL`, `COUNT`, `ANY`, `ALL`) | F90 | ✅ | With DIM= and MASK= | arrays_intrinsics |
| `IANY`, `IALL`, `IPARITY`, `PARITY` | F2008 | ✅ | With DIM= and MASK= (PARITY has no MASK) | iany_iall_parity |
| Locations (`MAXLOC`, `MINLOC`, `FINDLOC`) | Mixed | ✅ | DIM= for arrays of any rank, with MASK=, BACK= and NaNs as gfortran treats them; INTEGER, REAL and CHARACTER (FINDLOC also LOGICAL and COMPLEX). KIND= is not supported yet | arrays_intrinsics, array_locations, location_dim, location_dim_nan, maxloc_dim_out_of_range |
| Array transformations (`PACK`, `UNPACK`, `SPREAD`, `RESHAPE`, `TRANSPOSE`, `CSHIFT`, `EOSHIFT`) | F90 | 🟡 | Array SHIFT and BOUNDARY for CSHIFT and EOSHIFT, PAD= and ORDER= for RESHAPE; of these, only PACK takes structures (an ARRAY of rank 1 for types with array, ALLOCATABLE or POINTER components) | arrays_intrinsics, pack_structures_allocatable, assign_struct_array_deferred_char, array_transforms, reshape_pad_order, shift_arrays, reshape_order_bad, reshape_pad_type, eoshift_boundary_rank, arrayf_cshift_array_shift, pack_derived |
| `MERGE` | F90 | ✅ | Of structures too, with a scalar mask | arrays_intrinsics, merge_derived |
| `DOT_PRODUCT` | F90 | ✅ |  | arrays_intrinsics |
| `MATMUL` | F90 | ✅ | REAL(4) and REAL(8) results to the last bit as gfortran's (its library sums in blocks, with fused multiply-adds on some processors), except with a TRANSPOSE argument, which compiled code passes without a copy | arrays_intrinsics, matmul_bits |
| `NORM2` | F2008 | ✅ | With or without DIM=, bit for bit as gfortran computes it | norm2_storage_size, norm2_rounding, norm2_dim1, norm2_integer |
| `STORAGE_SIZE` | F2008 | 🟡 | Intrinsic types, CHARACTER (also of run-time length) and derived types laid out as gfortran lays them out; not types with ALLOCATABLE or POINTER components | norm2_storage_size, storage_size_alloc_comp |
| `IS_CONTIGUOUS` | F2008 | ✅ | As gfortran answers it: true for expressions and CONTIGUOUS objects, false for vector-subscripted sections, and for "simply contiguous" sections (strides of 1, and after the first partial dimension only single elements with constant bounds); otherwise from memory strides at run time, which an assumed-shape dummy takes from a section passed to it. A component taken across an array of structures is never contiguous | is_contiguous, is_contiguous_runtime, is_contiguous_static, is_contiguous_calls, is_contiguous_components, is_contiguous_scalar |
| `RANDOM_NUMBER`, `RANDOM_SEED` | F90 | ✅ | The host compiler's generator, so a seed given with PUT= gives the numbers gfortran gives | random_array, intrinsic_subroutines2, feature_random_seed_args, random_seed_put_short, random_seed_two_args |
| `CPU_TIME`, `SYSTEM_CLOCK`, `DATE_AND_TIME` | Mixed | ✅ | Array elements as the arguments they set | intrinsic_subroutines, intrinsic_subroutine_elements, intrinsic_subroutines2, feature_date_and_time, date_and_time_values_short |
| `GET_COMMAND_ARGUMENT`, `GET_ENVIRONMENT_VARIABLE` | F2003 | ✅ | Also the GNU extensions `GETCWD`, `ISNAN` and the subroutine `SYSTEM(COMMAND [, STATUS])` | command_line_intrinsics, isnan_extension, system_subroutine |
| `COMMAND_ARGUMENT_COUNT`, `GET_COMMAND`, `EXECUTE_COMMAND_LINE` | Mixed | ✅ | Program arguments follow `--` on sfort's command line. EXECUTE_COMMAND_LINE always waits for the command | command_line_intrinsics, execute_command_line |

## Parallel features

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| Coarrays | F2008; collectives F2018 | 🟡 | On one image, as gfortran -fcoarray=single runs them: coarray declarations (`[*]`, `[0:1, 2:*]`, CODIMENSION, ALLOCATABLE, dummies, of derived type, in modules), coindexed objects and assignments (a constant image index other than 1 is an error), THIS_IMAGE, NUM_IMAGES, IMAGE_INDEX, LCOBOUND, UCOBOUND, COSHAPE, FAILED_IMAGES, STOPPED_IMAGES, IMAGE_STATUS, SYNC ALL, IMAGES and MEMORY, CRITICAL, CO_SUM, CO_MIN, CO_MAX, CO_BROADCAST, CO_REDUCE, the STAT_ constants, LOCK and UNLOCK (LOCK_TYPE, ACQUIRED_LOCK=, STAT_LOCKED, STAT_UNLOCKED), EVENT POST, EVENT WAIT (UNTIL_COUNT=) and EVENT_QUERY (EVENT_TYPE); a lock this image already holds, unlocking a lock that is not locked, and waiting for posts that cannot come are run-time errors. Not several images, teams or FAIL IMAGE. `--compile` copies coarray units and builds with -fcoarray=single | coarray_basics, coarray_inquiries, coarray_procedures, coarray_image_two, coarray_not_coarray, coarray_corank, coarray_sync_images, coarray_broadcast_image, coarray_deferred_cobounds, lock_event, lock_twice, unlock_unlocked, event_wait_forever, lock_wrong_type, unlock_acquired, coarray_teams, coarray_end_critical |
| OpenMP and OpenACC directives | N/A | ➖ | Directives are comments, so a program runs serially, as with gfortran without -fopenmp |  |

## sfort

| Feature | Introduced | Status | Notes | Tests |
|---|---|---|---|---|
| A program in several source files, given in compilation order or in a list (`@files.txt`) | N/A | ✅ | Messages name the file and line | three_files, manifest_subdir, manifest_error |
| INTEGER overflow wrapping around (`-fwrapv`) | N/A | ✅ | Overflow is a runtime error by default; with `-fwrapv`, addition, subtraction, multiplication, negation, powers and SUM wrap around as in gfortran `-fwrapv` | integer_wraparound, integer_overflow_default |
| COMPLEX arrays passed as REAL ones and the reverse (`--complex-as-real`) | N/A | 🟡 | Off by default (a type mismatch is an error). A whole COMPLEX array passed to an explicit-shape or assumed-size REAL dummy array of its kind is twice as many REALs (real and imaginary parts in turn), a REAL one to a COMPLEX dummy half as many COMPLEX values: converted into a temporary and back after a call that may change it. `--emit-fortran` and `--compile` write the conversions as standard Fortran (a BLOCK with copies for CALL, TRANSFER for function references), except in units copied as written. Not array elements as the start of the sequence, or EQUIVALENCE of COMPLEX with REAL | complex_as_real |
| Running a program of an fpm package (`--fpm [name]`, `--test [name]`, `--example [name]`) | N/A | ✅ | Reads fpm.toml: executables, tests and examples (listed and auto-discovered, named as fpm names them), library source-dir and include-dir, path dependencies (recursively) and fetched git/registry ones in build/dependencies, dev-dependencies for tests and examples, implicit-typing, cpp macros and suffixes. Not fetching dependencies, C sources, fixed form | fpm_package, fpm_tests, fpm_missing_dep, fpm_several, fpm_unknown_name |
| Finding module files (`--dep`, `--deps-list`, `-I`) | N/A | ✅ | Files found by the modules they define, ordered so each module comes before its users, submodules after their modules; the program's directory before `-I` directories | dep_basic, dep_search_path, dep_preprocessed, dep_missing, dep_cycle, dep_ambiguous |
| Modules compiled by gfortran, used through their module files (`.mod`, versions 15 and 16) and object files | Extension | 🟡 | `-I` the .mod directory, object or library files (`-L`, `-l`); named constants, derived types, generics and procedure interfaces read into a stub; calls through generated wrappers (in the REPL and `--compile` too), for arguments native calls take; not CHARACTER, derived-type, ALLOCATABLE or POINTER arguments or ALLOCATABLE results yet, nor module variables | mod_files, mod_files_character |
| Native modules (`!$sfort native`), compiled by gfortran and called from sfort | Extension | 🟡 | INTEGER, REAL, COMPLEX and LOGICAL arguments of any kind and rank, OPTIONAL ones, scalar and explicit-shape results; not CHARACTER, derived-type, ALLOCATABLE, POINTER or procedure arguments. In the REPL, with background compilation, the procedures entered become one (see below) | native_module, native_module_ignored, native_across_files, native_unsupported_argument, native_procedures |
| Compiling to an executable through generated Fortran (`--compile`, `--emit-fortran`) | N/A | 🟡 | Every program compiles; units with type-bound procedures, interface bodies or IEEE_ARITHMETIC are copied as written rather than translated. Under implicit typing, the output declares each implicitly typed name, and each external function referenced, under IMPLICIT NONE. Enumeration types, VALUE arrays and constructors given unallocated ALLOCATABLE variables are translated into Fortran gfortran builds. Procedures and modules nothing refers to are left out, as are specifics of generic interfaces no reference resolves to (`--keep-unused` keeps them). With `--specifics`, references to generic procedures and operators of modules are written as references to their specific procedures, and generic interfaces no longer used are omitted. Comments are kept (not those on END lines). Checked by `run_tests.py --backend fortran` on all program tests | generic_operators, module_variables, enum_types, value_arrays, alloc_constructor_unallocated_args, prune_unused, prune_generic_specifics, emit_comments, specifics_option |
| The REPL | N/A | ✅ | Each line runs as it is entered; values persist | basics, program_units, objects |
| `let`, `const` and `reconst` in the REPL (as in ofort) | Extension | ✅ | `let x = value` declares x with the value's type, kind and rank (an array ALLOCATABLE, a non-literal CHARACTER value of deferred length) and assigns it; `const` declares a named constant (implied shape for an array, `len=*`); `reconst` replaces one in place; an optional shape `x(3)`; stored as standard Fortran | let_const, let_const_errors |
| Background compilation in the REPL (`.compile on`, `--background-compile`) | N/A | ✅ | The buffer's program is built by gfortran (through the backend, with bounds checking) while the next line is typed; `.run` runs the executable when the values kept are the buffer's, and `.time` also times it; a program gfortran cannot build is interpreted. The procedures entered are also built as a native module, so that every line calling them runs them compiled, with the values still kept by the session; those with arguments native calls do not take, SAVE variables, or uses of the program's variables (or any module with variables) stay interpreted; the session's PARAMETER declarations and derived types go into the native module, so procedures may use them, as does everything with --implicit-typing. `.compile wait` waits for the builds | background_compile, native_procedures |
| Run-time checks: undefined values, subscripts out of bounds, shapes that do not conform, unallocated arrays, INTEGER overflow, division by zero | N/A | ✅ | Errors that compiled code would not catch; an undefined variable passed to an INTENT(IN) dummy is an error only where the procedure uses it | undefined_read, undefined_intent_in_unused, undefined_intent_in_used, array_bounds, array_conform, array_unalloc, overflow4, division_by_zero |

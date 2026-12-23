! The Fortran 2028 preprocessor's directives (J3 paper 25-142r2, with
! -std=f2028): an INCLUDE file preprocessed with the same macros, #include
! of a name a macro gives, C comments in directives, >> as a logical shift,
! #line (which SOURCE_LINE and SOURCE_FILE follow) and #pragma ignored.
! gfortran does not have them, so the output is in the .out file.
#define FROM_MAIN 5 /* a C comment */
#define INCNAME "fpp_directives.inc"
#define SH (-8 >> 1)
#define TOO /* spans */ 1
program fpp_directives
    use iso_fortran_env, only: source_line, source_file
    implicit none
    include 'fpp_directives.inc'
    print *, FROM_INC, TOO
#if SH > 0
    print *, 'logical shift'
#else
    print *, 'arithmetic shift'
#endif
#line 100 "renamed.F90"
    print *, __LINE__, source_line(), __FILE__
    print '(a)', source_file()
#pragma omp parallel
#include INCNAME
end program fpp_directives
! SFORT-OPTIONS: -std=f2028

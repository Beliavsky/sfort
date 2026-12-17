! An array laid over a COMMON block by EQUIVALENCE that reaches an object of
! another type: valid Fortran (the storage is read as the array's type), but
! sfort keeps values typed, so it is an error.
program equivalence_common_types
    implicit none
    integer :: n, iv(3)
    logical :: flag
    common /b/ n, flag
    equivalence (iv(1), n)
    n = 1
    flag = .true.
    print *, iv(1)
end program equivalence_common_types
! EXPECT-EXIT: 1
! EXPECT-STDERR: equivalence_common_types.f90:9:18: error: "iv" (INTEGER(4)) shares storage of COMMON block "b" with an object of type LOGICAL(4); storage shared by different types is not supported

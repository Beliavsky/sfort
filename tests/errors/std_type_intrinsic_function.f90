module m
contains
  type(integer) function f()
    f = 1
  end function f
end module m
! SFORT-OPTIONS: -std=f2003
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_type_intrinsic_function.f90:3:3: error: TYPE(intrinsic-type-spec) is Fortran 2008, not allowed with -std=f2003

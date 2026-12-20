! John Burkardt's hyper_2f1_test.f90:69: "real ( kind = rk ) hyper_2f1",
! but hyper_2f1.f90 has COMPLEX FUNCTION hyper_2f1. (quadpack.f90:5827
! declares dqwgts REAL(4) where it is REAL(8); sphere_quad_test gives the
! subroutine polyterm_value_3d a type; l4lib_test CALLs the function
! i4_to_l4.) A reference must agree with the procedure's characteristics,
! here the type of the result (F2018 15.4.3.4.5, 15.5.2.2).
program burkardt_function_type
  implicit none
  real f
  print *, f ( 1.0 )
end program burkardt_function_type
complex function f ( x )
  implicit none
  real x
  f = cmplx ( x, 2.0 * x )
end function f

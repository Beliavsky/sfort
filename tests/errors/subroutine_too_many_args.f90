! A call of a module subroutine with more arguments than it has (as John
! Burkardt's geometry_test calls circle_lune_area_by_height_2d): the
! message names it a subroutine.
module m
contains
  subroutine s ( r, h )
    real r, h
    print *, r, h
  end subroutine s
end module m
program subroutine_too_many_args
  use m
  real area
  call s ( 1.0, 2.0, area )
end program subroutine_too_many_args
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_too_many_args.f90:14:22: error: too many arguments to subroutine "s"

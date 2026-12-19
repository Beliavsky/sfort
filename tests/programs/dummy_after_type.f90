! A procedure that defines a type before it declares its dummy arguments
! (sfort said "dummy argument has no type").
subroutine two(y)
  implicit none
  type :: pt
    real :: v
  end type pt
  type(pt) :: z
  real :: y
  z%v = 0.5
  y = 1 + z%v
end subroutine two

program dummy_after_type
  implicit none
  real :: x
  call two(x)
  print *, x
end program dummy_after_type

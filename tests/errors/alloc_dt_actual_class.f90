module m
  type t
    integer :: n = 0
  end type
  type, extends(t) :: u
  end type
contains
  subroutine s(a)
    type(t), allocatable, intent(inout) :: a
  end subroutine
  subroutine c(a)
    class(t), allocatable, intent(inout) :: a
  end subroutine
end module
program p
  use m
  class(t), allocatable :: x
  call s(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_dt_actual_class.f90:18:10: error: argument "a" of "s" is not polymorphic, so it cannot be a CLASS variable

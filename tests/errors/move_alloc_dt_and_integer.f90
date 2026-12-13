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
  type(t), allocatable :: x
  integer, allocatable :: y
  call move_alloc(y, x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: move_alloc_dt_and_integer.f90:19:19: error: the FROM argument of MOVE_ALLOC must be an ALLOCATABLE scalar of derived type, as the TO argument is

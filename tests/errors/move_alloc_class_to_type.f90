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
  class(t), allocatable :: y
  call move_alloc(y, x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: move_alloc_class_to_type.f90:19:3: error: the TO argument of MOVE_ALLOC must be polymorphic (CLASS), since FROM is

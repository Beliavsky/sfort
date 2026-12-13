module m
  type t
    integer :: n = 0
  end type
contains
  subroutine s(a)
    type(t), allocatable, intent(inout) :: a
  end subroutine
  subroutine r(a)
    type(t), allocatable, intent(in) :: a
    call s(a)
  end subroutine
end module
program p
  use m
  type(t), allocatable :: x
  call r(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_dt_intent_in_passed.f90:11:12: error: cannot pass INTENT(IN) argument "a" to argument "a", which is INTENT(INOUT)

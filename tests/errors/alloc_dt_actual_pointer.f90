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
  type(t), pointer :: x
  allocate(x)
  call s(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_dt_actual_pointer.f90:19:10: error: argument "a" of "s" is ALLOCATABLE, so it must be an ALLOCATABLE variable

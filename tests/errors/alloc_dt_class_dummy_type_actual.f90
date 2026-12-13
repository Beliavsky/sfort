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
  call c(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_dt_class_dummy_type_actual.f90:18:10: error: argument "a" of "c" is an ALLOCATABLE CLASS dummy, so it must be an ALLOCATABLE CLASS variable

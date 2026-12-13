module m
  type t
    real, pointer :: v(:) => null()
  end type
contains
  subroutine s(a)
    type(t), allocatable, intent(inout) :: a
  end subroutine
end module
program p
  use m
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_dt_heapless.f90:7:44: error: ALLOCATABLE scalar arguments of type(t) are not supported yet, since it has ALLOCATABLE array or POINTER components

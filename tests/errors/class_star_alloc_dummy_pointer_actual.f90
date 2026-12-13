module m
contains
  subroutine put(raw)
    class(*), allocatable, intent(out) :: raw
    allocate(raw, source=1)
  end subroutine
end module
program p
  use m
  class(*), pointer :: q
  call put(q)
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_alloc_dummy_pointer_actual.f90:11:12: error: argument "raw" of "put" is an ALLOCATABLE CLASS(*) dummy, so it must be an ALLOCATABLE CLASS(*) variable

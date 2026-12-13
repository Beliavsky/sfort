module m
contains
  subroutine put(raw)
    class(*), allocatable, intent(out) :: raw
    allocate(raw, source=1)
  end subroutine
  subroutine s(x)
    class(*), allocatable, intent(in) :: x
    call put(x)
  end subroutine
end module
program p
  use m
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_alloc_dummy_intent_in.f90:9:14: error: cannot assign to INTENT(IN) argument "x"

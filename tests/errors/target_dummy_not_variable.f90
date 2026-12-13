! An INTENT(INOUT) TARGET dummy, like any INTENT(INOUT) dummy, needs a variable.
program target_dummy_not_variable
  implicit none
  call s(3)
contains
  subroutine s(x)
    integer, target, intent(inout) :: x
    x = 1
  end subroutine
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: target_dummy_not_variable.f90:4:10: error: argument "x" of "s" is INTENT(INOUT), so it must be a variable

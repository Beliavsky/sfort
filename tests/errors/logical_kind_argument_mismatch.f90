program p
logical(1) :: b = .true.
call s(b)
contains
subroutine s(x)
   logical, intent(in) :: x
   print *, x
end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: logical_kind_argument_mismatch.f90:3:8: error: argument "x" of "s" must be LOGICAL(4), not LOGICAL(1)

! A substring of an INTENT(IN) dummy cannot be passed to an INTENT(INOUT) one.
module substring_actual_intent_in_m
contains
  subroutine s(x)
    character(*), intent(inout) :: x
    x = 'q'
  end subroutine
  subroutine u(v)
    character(*), intent(in) :: v
    call s(v(1:2))
  end subroutine
end module
program substring_actual_intent_in
  use substring_actual_intent_in_m
  call u('abcd')
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: substring_actual_intent_in.f90:10:12: error: cannot pass INTENT(IN) argument "v" to argument "x", which is INTENT(INOUT)

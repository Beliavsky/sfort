program p
    integer :: k
    call s(k)
contains
    subroutine s(n)
        integer, value, intent(out) :: n
        n = 1
    end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: value_intent_out.f90:6:40: error: VALUE argument "n" cannot be INTENT(OUT) or INTENT(INOUT)

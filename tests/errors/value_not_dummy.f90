program p
    call s(1)
contains
    subroutine s(n)
        integer, intent(in) :: n
        integer, value :: k
        k = n
    end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: value_not_dummy.f90:6:27: error: "k" is not a dummy argument, so it cannot have the VALUE attribute

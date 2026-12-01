module m
    implicit none
contains
    subroutine call_it(s)
        external s
        call s(1.5)
    end subroutine call_it
    subroutine wants_int(n)
        integer, intent(in) :: n
        print *, n
    end subroutine wants_int
end module m
program p
    use m
    implicit none
    call call_it(wants_int)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: implicit_dummy_mismatch.f90:6:9: error: the procedure passed as "s" does not match the arguments of this call

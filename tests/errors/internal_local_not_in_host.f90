program p
    implicit none
    call s()
    print *, hidden
contains
    subroutine s()
        integer :: hidden
        hidden = 1
    end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: internal_local_not_in_host.f90:4:14: error: undeclared variable "hidden"

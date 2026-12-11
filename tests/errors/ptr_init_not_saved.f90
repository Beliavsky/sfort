program p
    call sub()
contains
    subroutine sub()
        real, target :: y
        real, pointer :: s => y
        y = 2
        print *, s
    end subroutine sub
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ptr_init_not_saved.f90:6:31: error: the target "y" of the initial value of pointer "s" must be SAVEd

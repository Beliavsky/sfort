program p
    implicit none
    interface
        subroutine nowhere(x)
            real, intent(in) :: x
        end subroutine nowhere
    end interface
    call nowhere(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ext_interface_missing.f90:8:5: error: "nowhere" has an interface, but the program does not define it (no external procedure of that name)

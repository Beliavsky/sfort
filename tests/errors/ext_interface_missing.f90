program p
    implicit none
    interface
        subroutine nowhere(x)
            real, intent(in) :: x
        end subroutine nowhere
    end interface
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ext_interface_missing.f90:4:9: error: the interface describes subroutine "nowhere", but there is no such external procedure in this file

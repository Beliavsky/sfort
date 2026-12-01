program p
    implicit none
    integer :: g
    interface g
    end interface
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: generic_name_is_variable.f90:4:5: error: "g" is already declared, so it cannot be a generic name here

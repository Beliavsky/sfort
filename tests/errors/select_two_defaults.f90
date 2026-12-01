program p
    implicit none
    integer :: k
    k = 1
    select case (k)
    case default
    case default
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_two_defaults.f90:7:5: error: CASE DEFAULT is given twice

program p
    implicit none
    integer :: k, m
    k = 1
    m = 2
    select case (k)
    case (m)
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_not_constant.f90:7:11: error: "m" is a variable, not a named constant

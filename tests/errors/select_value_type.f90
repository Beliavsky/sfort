program p
    implicit none
    integer :: k
    k = 1
    select case (k)
    case ('a')
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_value_type.f90:6:11: error: a CASE value must have the type of the SELECT CASE expression (INTEGER), not CHARACTER

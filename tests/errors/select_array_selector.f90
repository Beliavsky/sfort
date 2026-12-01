program p
    implicit none
    integer :: v(2)
    v = 1
    select case (v)
    case (1)
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_array_selector.f90:5:18: error: the SELECT CASE expression must be a scalar

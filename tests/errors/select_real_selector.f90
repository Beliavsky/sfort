program p
    implicit none
    real :: x
    x = 1
    select case (x)
    case (1)
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_real_selector.f90:5:18: error: SELECT CASE needs an INTEGER, CHARACTER or LOGICAL expression, not REAL(4)

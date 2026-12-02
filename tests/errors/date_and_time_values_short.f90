program p
    implicit none
    integer :: v(5)
    call date_and_time(values=v)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: date_and_time_values_short.f90:4:31: error: the VALUES argument of DATE_AND_TIME has 5 elements; it needs at least 8

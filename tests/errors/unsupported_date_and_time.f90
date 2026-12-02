program p
character(8) :: d
integer :: v(8)
call date_and_time(date=d, values=v)
print *, len(d), v(1) > 2000
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_date_and_time.f90:4:1: error: the intrinsic subroutine "date_and_time" is not supported yet

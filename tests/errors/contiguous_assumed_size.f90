program p
real :: y(3)
call s(y)
contains
subroutine s(x)
real, contiguous :: x(*)
end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: contiguous_assumed_size.f90:6:21: error: "x" has the CONTIGUOUS attribute but is not an array pointer or an assumed-shape array

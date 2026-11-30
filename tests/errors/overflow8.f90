program overflow8
  implicit none
  integer(8) :: x
  x = huge(x)
  x = x + 1
end program overflow8
! EXPECT-EXIT: 2
! EXPECT-STDERR: overflow8.f90:5:9: error: INTEGER overflow

program p
include 'inc_part.inc'
print *, k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_include_main.f90:2:1: error: INCLUDE lines are not supported yet

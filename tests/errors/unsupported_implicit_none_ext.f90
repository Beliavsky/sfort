program p
implicit none (type, external)
integer :: i = 1
print *, i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_implicit_none_ext.f90:2:15: error: IMPLICIT NONE with a list, as in IMPLICIT NONE (TYPE, EXTERNAL), is not supported yet

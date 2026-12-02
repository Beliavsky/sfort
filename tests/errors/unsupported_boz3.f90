program p
integer :: i, j, k
i = int(z'ff'); j = int(b'101'); k = int(o'17')
print *, i, j, k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_boz3.f90:3:9: error: BOZ literal constants, such as z'ff', are not supported yet

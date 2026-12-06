program p
print *, int(z'')
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_empty.f90:2:14: error: a BOZ literal constant needs at least one digit

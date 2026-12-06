program p
print *, int(z'ff', z'4')
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_kind.f90:2:21: error: a BOZ literal constant cannot be a KIND

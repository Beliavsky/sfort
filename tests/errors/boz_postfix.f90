program p
print *, int('ff'z)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_postfix.f90:2:14: error: a BOZ literal constant is written with its letter first, as in z'ff', not in the nonstandard form 'ff'z

program p
print *, int(x'ff')
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_x_prefix.f90:2:14: error: a hexadecimal BOZ literal constant is written with Z, not the nonstandard X

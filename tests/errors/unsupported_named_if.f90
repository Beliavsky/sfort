program p
integer :: i = 2
outer: if (i > 1) then
  print *, 'big'
end if outer
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_named_if.f90:3:8: error: construct names are only supported on DO, SELECT CASE, BLOCK and ASSOCIATE constructs

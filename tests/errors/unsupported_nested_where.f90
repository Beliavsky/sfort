program p
real :: a(4) = [1., -2., 3., -4.]
where (a > 0)
  where (a > 2) a = 0
end where
print *, a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_nested_where.f90:4:3: error: nested WHERE constructs are not supported yet

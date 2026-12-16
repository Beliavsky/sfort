program p
  real :: t(2)
  print *, etime(t)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: gnu_unsupported.f90:3:12: error: the GNU extension "etime" is not supported; the standard has CPU_TIME

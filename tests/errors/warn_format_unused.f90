! -Wformat-unused: two items for a format of three data edit descriptors;
! items ending inside a repeated descriptor (10f8.3) are not reported.
program warn_format_unused
  implicit none
  print '(10f8.3)', 1.0, 2.0
  print '(i5, i5, f8.3)', 1, 2
end program warn_format_unused
! SFORT-OPTIONS: -Wformat-unused
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_format_unused.f90:6:9: warning: 2 output items, but the format has more data edit descriptors: the rest of the format is not used [-Wformat-unused]

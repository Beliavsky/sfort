! -Wformat-unused: items ending inside a repeat count at the end of the
! format (10f8.3), where *(f8.3) would write any number; two items for a
! format of three data edit descriptors; items ending inside a repeated
! descriptor before more descriptors (2f8.3, " end", f8.3), which output
! does not reach. Not an unlimited repeat, *(f8.3).
program warn_format_unused
  implicit none
  print '(10f8.3)', 1.0, 2.0
  print '(i5, i5, f8.3)', 1, 2
  print '(i6, 2f8.3, " end", f8.3)', 1, 2.0
  print '(i6, f8.3)', 1
  print '(*(f8.3))', 1.0, 2.0
end program warn_format_unused
! SFORT-OPTIONS: -Wformat-unused
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_format_unused.f90:8:9: warning: 2 output items, but the format's last repeat count is larger: an unlimited repeat, *(...), writes as many as are given [-Wformat-unused]
! (Then:)
! warn_format_unused.f90:9:9: warning: 2 output items, but the format has more data edit descriptors: the rest of the format is not used [-Wformat-unused]
! warn_format_unused.f90:10:9: warning: 2 output items, but the format has more data edit descriptors: the rest of the format is not used [-Wformat-unused]
! warn_format_unused.f90:11:9: warning: 1 output item, but the format has more data edit descriptors: the rest of the format is not used [-Wformat-unused]

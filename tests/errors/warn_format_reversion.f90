! -Wformat-reversion: three scalar items for two data edit descriptors; an
! array meeting a repeated descriptor is not reported.
program warn_format_reversion
  implicit none
  integer :: v(6) = [1, 2, 3, 4, 5, 6]
  print '(3i3)', v
  print '(i5, f8.3)', 1, 2.0, 3
end program warn_format_reversion
! SFORT-OPTIONS: -Wformat-reversion
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_format_reversion.f90:7:9: warning: more output items (3) than data edit descriptors (2) in the format: format reversion writes the rest on new records [-Wformat-reversion]

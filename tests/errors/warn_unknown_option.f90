! An unknown warning name is an error of the command line.
program warn_unknown_option
  implicit none
  print *, 1
end program warn_unknown_option
! SFORT-OPTIONS: -Wno-such-warning
! EXPECT-EXIT: 1
! EXPECT-STDERR: sfort: unknown warning in -Wno-such-warning; see --help for the warnings

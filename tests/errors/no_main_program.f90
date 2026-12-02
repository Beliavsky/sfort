! A file with only comments and a module: sfort runs programs, so it needs a main program.
module m
end module m
! EXPECT-EXIT: 1
! EXPECT-STDERR: no_main_program.f90:6:1: error: the file has no main program

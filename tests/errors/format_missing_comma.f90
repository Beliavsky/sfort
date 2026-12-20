! A format with no comma between two edit descriptors, (F5.1 F5.1), as in
! John Burkardt's ellipse_test: gfortran compiles it (a legacy extension)
! but stops when the format is used, as sfort does. (No comma is needed
! after P or a string, or around / and :.)
program format_missing_comma
  implicit none
  write ( *, '(1pe12.4/f5.1:''x'')' ) 1.5, 2.5
  write ( *, '(  f5.1  f5.1)' ) 1.5, 2.5
end program format_missing_comma
! EXPECT-EXIT: 2
! EXPECT-STDERR: format_missing_comma.f90:8:3: error: Missing comma between descriptors in the format "(  f5.1  f5.1)", before "f5.1)"

! A CHARACTER literal of kind 4, which sfort lacks.
program char_literal_kind_4
  implicit none
  integer, parameter :: ucs4 = 4
  print *, ucs4_'x'
end program char_literal_kind_4
! EXPECT-EXIT: 1
! EXPECT-STDERR: char_literal_kind_4.f90:5:12: error: CHARACTER kind 4 is not supported (use 1)

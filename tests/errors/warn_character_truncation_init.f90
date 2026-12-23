! -Wcharacter-truncation: an initializer longer than the variable.
program warn_character_truncation_init
  implicit none
  character(3) :: s = 'hello'
  print *, s
end program warn_character_truncation_init
! SFORT-OPTIONS: -Wcharacter-truncation
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_character_truncation_init.f90:4:23: warning: CHARACTER expression is being truncated (5/3) [-Wcharacter-truncation]

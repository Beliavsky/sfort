! -Wcharacter-truncation: a value of known length assigned to a shorter
! CHARACTER variable (gfortran's message).
program warn_character_truncation
  implicit none
  character(4) :: c
  character(2) :: two = 'ab'
  c = two//'cd'
  c = 'abcdef'
  print *, c
end program warn_character_truncation
! SFORT-OPTIONS: -Wcharacter-truncation
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_character_truncation.f90:8:7: warning: CHARACTER expression will be truncated in assignment (6/4) [-Wcharacter-truncation]

program unsupported_character
  implicit none
  character(len=10) :: name
end program unsupported_character
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_character.f90:3:3: error: CHARACTER declarations are not supported yet

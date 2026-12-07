program p
write (*, *, delim=1) 'a'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_mode_not_character.f90:2:20: error: DELIM= must be a CHARACTER scalar

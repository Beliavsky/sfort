program p
integer, parameter :: ucs4 = selected_char_kind('ISO_10646')
character(kind=ucs4, len=3) :: s
print *, ucs4
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_character_kind_4.f90:3:1: error: CHARACTER kind 4 is not supported (use 1)

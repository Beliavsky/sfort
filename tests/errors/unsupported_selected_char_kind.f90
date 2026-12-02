program p
integer, parameter :: ck = selected_char_kind('ascii')
character(kind=ck, len=3) :: s = 'abc'
print *, ck, s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_selected_char_kind.f90:2:28: error: the intrinsic function "selected_char_kind" is not supported yet

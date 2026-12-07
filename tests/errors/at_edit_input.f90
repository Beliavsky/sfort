program p
character(5) :: s, line = 'abc'
read (line, '(at)') s
print *, s
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: at_edit_input.f90:3:21: error: the edit descriptor AT cannot be used for input

program p
    implicit none
    print *, 'a' // 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: char_concat_number.f90:3:18: error: the operands of // must be CHARACTER, not CHARACTER and INTEGER(4)

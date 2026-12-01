program p
    implicit none
    character(len=10) :: f
    f = '(i5'
    print f, 1
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: char_runtime_format.f90:5:5: error: invalid format "(i5": the format has no closing ")"

program p
    implicit none
    character(len=3) :: w(2)
    w = 'ab'
    print *, trim(w)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: char_trim_array.f90:5:19: error: the argument of TRIM must be a scalar

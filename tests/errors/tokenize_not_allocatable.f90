program p
implicit none
integer :: f(3), l(3)
call tokenize('a,b', ',', f, l)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tokenize_not_allocatable.f90:4:27: error: the FIRST argument of TOKENIZE must be an ALLOCATABLE array of rank 1

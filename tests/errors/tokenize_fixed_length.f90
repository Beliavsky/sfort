program p
implicit none
character(len=5), allocatable :: t(:)
call tokenize('a,b', ',', t)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tokenize_fixed_length.f90:4:27: error: the TOKENS argument of TOKENIZE must have deferred length (len=:)

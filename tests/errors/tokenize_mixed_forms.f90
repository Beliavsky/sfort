program p
implicit none
character(len=:), allocatable :: t(:)
integer, allocatable :: l(:)
call tokenize('a,b', ',', tokens=t, last=l)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tokenize_mixed_forms.f90:5:37: error: TOKENIZE takes TOKENS and SEPARATOR, or FIRST and LAST

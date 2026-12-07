! TOKENIZE (F2023): the tokens of a string (padded to the longest) and its
! separators, or the tokens' first and last positions. gfortran 17 does not
! have it; rfortran gives the same values as tokenize_intrinsic.out.
! BACKEND-SKIP: TOKENIZE (gfortran lacks it and the backend does not lower it yet)
program tokenize_intrinsic
implicit none
character(len=:), allocatable :: tokens(:), seps(:)
integer, allocatable :: first(:), last(:)
integer :: i
call tokenize('alpha, beta;gamma,,delta', ',;', tokens, seps)
print *, size(tokens), len(tokens)
do i = 1, size(tokens)
   print *, i, '[', tokens(i), ']'
end do
print *, size(seps), '[', seps, ']'
call tokenize('alpha, beta;gamma,,delta', ',;', first, last)
print *, first
print *, last
call tokenize('one', ' ', tokens)
print *, size(tokens), len(tokens), tokens
call tokenize(string='', set=',', first=first, last=last)
print *, size(first), first, last
call tokenize(',', ',', tokens, seps)
print *, size(tokens), len(tokens), size(seps)
end program tokenize_intrinsic

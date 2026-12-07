! TOKENIZE (F2023): the tokens of a string (padded to the longest) and its
! separators, or the tokens' first and last positions, in a main program and
! a module procedure, with INTEGER(8) positions too. gfortran 17 does not
! have it (sfort --compile supplies it); rfortran gives the same values as
! tokenize_intrinsic.out.
module words
implicit none
contains
subroutine count_words(line)
   character(*), intent(in) :: line
   character(len=:), allocatable :: w(:)
   integer(8), allocatable :: f(:), l(:)
   call tokenize(line, ' ', w)
   print *, 'words:', size(w), '[', w, ']'
   call tokenize(string=line, set=' ', first=f, last=l)
   print *, f, l
end subroutine count_words
end module words

program tokenize_intrinsic
use words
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
call count_words('the quick  brown fox ')
end program tokenize_intrinsic

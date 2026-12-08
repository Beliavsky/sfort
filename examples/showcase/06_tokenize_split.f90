! Title: TOKENIZE and SPLIT
! Standard: Fortran 2023
! TOKENIZE breaks a string into tokens at any of a set of separators, into
! an allocatable array (or into first and last positions); SPLIT finds one
! token at a time.
program tokens
implicit none
character(:), allocatable :: words(:), seps(:)
integer, allocatable :: first(:), last(:)
character(*), parameter :: line = 'alpha,beta;gamma,,delta'
integer :: i, pos
call tokenize(line, ',;', words, seps)
do i = 1, size(words)
   print '(i0, ": [", a, "]")', i, trim(words(i))
end do
print '(a, *(1x, a))', 'separators:', seps
call tokenize(line, ',;', first, last)
print '(*(i0, "-", i0, :, " "))', (first(i), last(i), i = 1, size(first))
pos = 0
do
   call split(line, ';', pos)
   print '(a, i0)', 'split at ', pos
   if (pos > len(line)) exit
end do
end program tokens

! LEN of an unallocated ALLOCATABLE dummy of assumed length: the length of
! the actual argument, as in a declaration of a local of that length.
program len1
implicit none
character (len=7), allocatable :: lines(:)
call fill(lines)
print *, size(lines), len(lines), lines
contains
subroutine fill(lines)
character (len=*), intent(out), allocatable :: lines(:)
character (len=len(lines)), allocatable :: tmp(:)
print *, len(lines), allocated(lines)
allocate (tmp(2))
tmp = [character(len=5) :: 'abc', 'defgh']
lines = tmp
end subroutine fill
end program len1

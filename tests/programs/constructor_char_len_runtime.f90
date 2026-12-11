! Typed array constructors whose CHARACTER length is not a constant, as
! [character(len=len(v)+2) :: v, 'xy'], set at run time.
program cl
implicit none
character(len=:), allocatable :: parts(:)
integer :: n
n = 3
parts = [character(len=n) :: 'a', 'bcdef']
print *, '[', parts, ']', len(parts), size(parts)
parts = [character(len=len(parts)+2) :: parts, 'xy']
print *, '[', parts, ']', len(parts), size(parts)
print *, len([character(len=n*2) :: 'q']), [character(len=0) :: 'zz', 'w']
end program

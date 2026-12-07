! TYPEOF and CLASSOF (F2023) of entities declared in the same unit or a
! host, which the parser gives the type spec of (kind and length included),
! so that the Fortran backend writes ordinary declarations. gfortran 17
! does not have them; the expected output is in typeof_local.out.
module typeof_local_m
implicit none
type :: cell
   integer :: n = 0
end type cell
type(cell), save :: proto
contains
subroutine bump(c)
   classof(proto), intent(inout) :: c
   c%n = c%n + 1
end subroutine bump
end module typeof_local_m
program typeof_local
use typeof_local_m
implicit none
integer(8) :: count = 7
typeof(count) :: twice
character(len=5) :: word = 'hello'
typeof(word) :: other(2)
type(cell) :: c
typeof(c) :: d
twice = 2*count
other = [character(len=5) :: 'ab', 'abcdefg']
call bump(c)
call bump(c)
d = c
print *, twice, kind(twice), len(other), '[', other, ']', d%n
call nested()
contains
subroutine nested()
   typeof(twice) :: h
   h = huge(h)
   print *, h, kind(h)
end subroutine nested
end program typeof_local

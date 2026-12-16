! Deferred-length CHARACTER array components, character(len=:), allocatable
! :: columns(:) (as in DataFrame's Table type): assignment, which gives the
! length; ALLOCATE with a type-spec; elements and sections assigned, padded
! or cut to the length; structure assignment, constructors, function
! results, INTENT(OUT), arrays of structures, READ. Also elements of a
! deferred-length CHARACTER variable assigned. gfortran 17 copies such a
! component into a deferred-length variable wrongly ("longlonglong"), so
! the output, which ifx 2025 gives, is in the .out file.
! BACKEND-SKIP: gfortran copies a deferred-length CHARACTER array component wrongly (ifx builds the translation right)
module tm
implicit none
type :: table
   character(len=:), allocatable :: columns(:)
   real, allocatable :: values(:,:)
   character(len=8) :: name = 'none'
end type table
contains
subroutine show(t)
type(table), intent(in) :: t
integer :: i
if (.not. allocated(t%columns)) then
   print *, 'unallocated'
   return
end if
print *, size(t%columns), len(t%columns), ' ', t%name
do i = 1, size(t%columns)
   print "(3a)", "[", t%columns(i), "]"
end do
end subroutine show
function make(names) result(t)
character(len=*), intent(in) :: names(:)
type(table) :: t
t%columns = names
allocate (t%values(2, size(names)))
t%values = 1.0
end function make
subroutine rename(t, k, s)
type(table), intent(inout) :: t
integer, intent(in) :: k
character(len=*), intent(in) :: s
t%columns(k) = s
end subroutine rename
subroutine reset(t)
type(table), intent(out) :: t
t%name = 'reset'
end subroutine reset
end module tm
program p
use tm
implicit none
type(table) :: a, b, v(2)
character(len=:), allocatable :: c(:)
character(len=20) :: line
call show(a)
a%columns = [character(len=5) :: 'x', 'yy', 'zzz']
call show(a)
a%columns = ['abcdefg', 'hij    ']
b = a
b%columns(1) = 'q'
call show(b)
call show(a)
b = make(['col1', 'col2', 'col3'])
call rename(b, 2, 'renamed-col')
call show(b)
b%columns(2:3) = 'zz'
call show(b)
b%columns(1:2) = ['longer-than-four', 's               ']
call show(b)
c = b%columns
c(3) = 'abcdefgh'
print *, len(c), size(c), '[', c, ']'
b%columns = c
call show(b)
deallocate (b%columns)
call show(b)
allocate (character(len=6) :: b%columns(2))
b%columns(1) = 'one'
b%columns(2) = 'two'
call show(b)
call reset(b)
call show(b)
v(1)%columns = ['p', 'q']
v(2) = a
call show(v(1))
call show(v(2))
v(2)%columns(2) = 'X'
call show(v(2))
a = table(['n1 ', 'n22'], null(), 'ctor')
call show(a)
a%columns = [character(len=3) :: a%columns, 'n3']
call show(a)
line = 'alpha beta'
read (line, *) a%columns(1:2)
call show(a)
end program p

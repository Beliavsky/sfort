! LOGICAL(1) and LOGICAL(C_BOOL) in practice: BIND(C) types and procedures
! with VALUE dummies, generic resolution by LOGICAL kind, assumed-shape
! dummies, PARAMETER arrays, conversion by assignment, typed constructors,
! WHERE masks, CLASS(*) and TYPE IS (LOGICAL(1)), unformatted stream records
! (1, 2 or 8 bytes an item).
module logical_kinds_c_bool_m
use, intrinsic :: iso_c_binding, only: c_bool, c_int
implicit none
type, bind(c) :: rec_t
   integer(c_int) :: id = 0
   logical(c_bool) :: on = .false.
   logical(c_bool) :: seen(3) = .false.
end type rec_t
interface describe
   module procedure describe1, describe4, describe8
end interface describe
contains
function describe1(x) result(s)
   logical(1), intent(in) :: x
   character(:), allocatable :: s
   s = merge('L1:T', 'L1:F', x)
end function describe1
function describe4(x) result(s)
   logical, intent(in) :: x
   character(:), allocatable :: s
   s = merge('L4:T', 'L4:F', x)
end function describe4
function describe8(x) result(s)
   logical(8), intent(in) :: x
   character(:), allocatable :: s
   s = merge('L8:T', 'L8:F', x)
end function describe8
logical(c_bool) function both(a, b) bind(c)
   logical(c_bool), value :: a, b
   both = a .and. b
end function both
subroutine flip(v)
   logical(1), intent(inout) :: v(:)
   v = .not. v
end subroutine flip
end module logical_kinds_c_bool_m
program logical_kinds_c_bool
use logical_kinds_c_bool_m
implicit none
type(rec_t) :: r
logical(1), allocatable :: m(:)
logical(1), parameter :: table(4) = [.true._1, .false._1, .true._1, .true._1]
logical(2) :: h(2)
logical :: d(4)
class(*), allocatable :: u
integer :: unit, sz, i
real :: x(4) = [1.0, -2.0, 3.0, -4.0]
r%on = .true.
r%seen(2) = .true.
print *, r%id, r%on, r%seen, storage_size(r), kind(r%seen)
print *, describe(.true._1), describe(.false.), describe(.true._8), describe(r%on), describe(table(2))
print *, both(r%on, logical(.true., 1)), both(.true._1, r%seen(1))
m = table
call flip(m)
print *, m, size(m), kind(m)
d = m
h = [logical(2) :: .true., d(2)]
print *, d, h, kind([logical(1) :: .true., .false.])
where (table) x = 0
print *, x, count(table), any(.not. table), merge(1, 2, table)
do i = 1, 4
   if (table(i) .neqv. m(i)) print *, i, 'differs'
end do
u = .true._1
select type (u)
type is (logical(1))
   print *, 'logical(1)', u
type is (logical)
   print *, 'logical', u
end select
open (newunit=unit, status='scratch', form='unformatted', access='stream')
write (unit) table, h, .true._8
inquire (unit, size=sz)
print *, sz
rewind (unit)
m = [.false._1, .false._1, .false._1, .false._1]
read (unit) m
print *, m
close (unit)
end program logical_kinds_c_bool

! ELEMENTAL type-bound procedures called on arrays of objects (whole
! arrays, components, sections, an inherited binding on
! an extension, an assumed-shape dummy), with CLASS passed-object dummies:
! each element is the PASS argument in turn. Also ELEMENTAL procedures
! called directly with arrays for CLASS dummies, and an ELEMENTAL (so PURE)
! subroutine changing its CLASS dummy.
module date_mod
implicit none
type :: date
   integer :: year = 0, month = 0, day = 0
contains
   procedure :: to_str, days, bump
end type date
type, extends(date) :: stamp
   integer :: hour = 0
end type stamp
contains
pure elemental function to_str(this) result(s)
class(date), intent(in) :: this
character(len=10) :: s
write (s, "(i4.4,'-',i2.2,'-',i2.2)") this%year, this%month, this%day
end function to_str

elemental integer function days(this, k)
class(date), intent(in) :: this
integer, intent(in) :: k
days = this%day + k
end function days

elemental subroutine bump(this, k)
class(date), intent(inout) :: this
integer, intent(in) :: k
this%day = this%day + k
end subroutine bump

subroutine show(a)
type(date), intent(in) :: a(:)
print *, a%days(100)
end subroutine show
end module date_mod

program elemental_binding_array
use date_mod
implicit none
type :: frame
   type(date), allocatable :: index(:)
end type frame
type(date) :: d(4)
type(stamp) :: s(3)
type(frame) :: f
character(len=10), allocatable :: lab(:)
integer :: i
d = [(date(2000, 1, i), i = 1, 4)]
print *, to_str(d)
lab = d%to_str()
print *, lab
f%index = d(2:4)
print "(a)", f%index%to_str()
print *, d%days(10), d(2:3)%days([1, 2])
call d%bump(10)
print *, d%day
call bump(d, [1, 2, 3, 4])
print *, d%day
call show(d(1:3))
print *, d(1)%to_str()
s%day = [5, 6, 7]
print *, s%days(1)
call s%bump(2)
print *, s%day, s(2:3)%days(0)
end program elemental_binding_array

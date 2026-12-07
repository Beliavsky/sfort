! Initial values of arrays of derived type (F90): PARAMETER tables of
! structure constructors, an array (rank 2 too) from one constructor, array
! constructors whose elements leave defaults out, array component defaults.
module derived_array_initial_m
implicit none
type :: elem
   integer :: z
   character(len=2) :: sym
   real :: mass
end type elem
type(elem), parameter :: table(3) = [elem(1, 'H', 1.008), elem(2, 'He', 4.003), elem(6, 'C', 12.011)]
type :: pt
   integer :: x = 0, y = 0
end type pt
type(pt), save :: grid(2, 2) = pt(1, 1)
end module derived_array_initial_m
program derived_array_initial
use derived_array_initial_m
implicit none
type(pt) :: row(3) = [pt(1, 2), pt(3, 4), pt(5)]
type(pt) :: same(4) = pt(y=7)
integer :: i
type :: wv
   real :: v(2) = [9., 8.]
   integer :: n
end type wv
type(wv) :: ws(2) = [wv(n=1), wv([1., 2.], 2)]
print *, table(2)%sym, table%z, table(3)%mass
print *, row%x, row%y
print *, same%x, same%y
print *, grid%x, grid(2, 1)%y
print *, ws(1)%v, ws(2)%v, ws%n
print *, [(table(i)%sym, i = 3, 1, -1)]
row(2)%x = 30
print *, row%x
end program derived_array_initial

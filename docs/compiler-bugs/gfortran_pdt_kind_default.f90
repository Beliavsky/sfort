! gfortran 17: a KIND type parameter used in the kind of a component that has
! a default value is rejected: "Cannot convert INTEGER(4) to INTEGER(0)".
! Expected: 7 2 4.
program gfortran_pdt_kind_default
implicit none
type :: pair(k)
   integer, kind :: k = 4
   integer(k) :: x = 1, y = 2
end type
type(pair) :: p
p = pair(x=7)
print *, p%x, p%y, kind(p%x)
end program gfortran_pdt_kind_default

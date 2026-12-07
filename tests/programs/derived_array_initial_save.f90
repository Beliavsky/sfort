! A PARAMETER array of structures in constant expressions, and an initialized
! (so SAVE) array of structures in a procedure.
program derived_array_initial_save
implicit none
type :: kv
   character(len=4) :: key
   integer :: val
end type kv
type(kv), parameter :: defaults(2) = [kv('a', 1), kv('bb', 22)]
integer, parameter :: nd = size(defaults)
integer :: i
do i = 1, 2
   call counter()
end do
print *, nd, defaults(nd)%key, sum(defaults%val)
contains
subroutine counter()
   type(kv) :: seen(2) = kv('none', 0)
   seen(1)%val = seen(1)%val + 1
   print *, seen%val, seen(2)%key
end subroutine counter
end program derived_array_initial_save

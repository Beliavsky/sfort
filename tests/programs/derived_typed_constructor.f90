! Array constructors of structures with a type-spec: [t ::] (empty) to start
! a list, [t :: t(1), ...], and appending with list = [list, t(k)].
program derived_typed_constructor
implicit none
type :: t
   integer :: i
   character(len=3) :: s = 'x'
end type
type(t), allocatable :: list(:), b(:)
type(t) :: fixed(2)
integer :: k
list = [t ::]
print *, size(list), allocated(list)
do k = 1, 3
   list = [list, t(k*10)]
end do
print *, size(list), list%i, list%s
b = [t :: t(1, 'a'), t(2, 'b')]
fixed = [t :: t(5), t(6, 'yy')]
print *, b%i, b%s, fixed%i, fixed%s
list = [t :: list(3), list(1)]
print *, list%i
end program derived_typed_constructor

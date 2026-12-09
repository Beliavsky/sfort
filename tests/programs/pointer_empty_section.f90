! A pointer to an empty section of an array: associated, with size 0, and
! usable in array expressions and as an argument.
program pointer_empty_section
implicit none
real, target :: x(5) = [1.0, 2.0, 3.0, 4.0, 5.0]
real, target :: m(3, 4)
real, pointer :: p(:), q(:, :)
integer :: i
m = 1.0
do i = 0, 2
   p => x(:i)
   print *, i, associated(p), size(p), sum(p), lbound(p), ubound(p), total(p)
end do
p => x(4:3)
print *, size(p), shape(p), sum(p)
q => m(:, 3:2)
print *, shape(q), size(q), sum(q)
p => x(3:)
print *, size(p), sum(p)
contains
real function total(v)
real, intent(in) :: v(:)
total = sum(v) + size(v)
end function total
end program pointer_empty_section

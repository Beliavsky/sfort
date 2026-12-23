! MAXLOC, MINLOC and FINDLOC with a BACK argument that is not a constant
! (Fujitsu 0048): with and without DIM and MASK, positional and keyword.
program location_back_variable
  implicit none
  integer :: a(6) = [3, 1, 3, 2, 3, 1], m(2, 3), i
  logical :: b, l(2, 3)
  m = reshape(a, [2, 3])
  l = m /= 2
  do i = 0, 1
    b = i == 1
    print *, findloc(a, 3, back=b), maxloc(a, back=b), minloc(a, back=b)
    print *, findloc(m, 3, dim=2, back=b), maxloc(m, 1, l, 4, b)
    print *, minloc(m, mask=l, back=b), findloc(m, value=1, dim=1, mask=l, kind=1, back=b)
  end do
end program location_back_variable

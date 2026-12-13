! An absent OPTIONAL dummy passed on to an OPTIONAL dummy that may change
! it (INTENT(INOUT), INTENT(OUT) or none) is absent there too; a present
! one is changed through it. Scalars, arrays and structures.
module m
  implicit none
  type j
    character(len=:), allocatable :: s
    integer :: uid = 0
    character(len=5) :: ts = 'abcde'
  end type
contains
  subroutine outer(x, y, z, w)
    integer, intent(inout), optional :: x
    real, intent(inout), optional :: y(:)
    type(j), intent(inout), optional :: z
    integer, optional :: w
    print *, 'outer', present(x), present(y), present(z), present(w)
    call inner(x, y, z, w)
    call setw(w)
  end subroutine
  subroutine inner(x, y, z, w)
    integer, intent(inout), optional :: x
    real, intent(inout), optional :: y(:)
    type(j), intent(inout), optional :: z
    integer, intent(out), optional :: w
    print *, 'inner', present(x), present(y), present(z), present(w)
    if (present(x)) x = x + 1
    if (present(y)) y = y + 1
    if (present(z)) then
      z%uid = z%uid + 1
      z%s = 'set'
      z%ts = 'xyz'
    end if
    if (present(w)) w = 42
  end subroutine
  subroutine setw(w)
    integer, optional :: w
    if (present(w)) w = w + 1
  end subroutine
end module
program p
  use m
  implicit none
  integer :: a = 1, b = 0
  real :: r(2) = 0
  type(j) :: q
  call outer()
  call outer(a, r, q, b)
  print *, a, r, q%uid, q%s, ' ', q%ts, b
  call outer(x=a, w=b)
  print *, a, b
end program

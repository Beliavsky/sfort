! An unallocated ALLOCATABLE or disassociated POINTER actual argument of a
! non-ALLOCATABLE, non-POINTER OPTIONAL dummy makes it absent (F2008): for
! arrays, scalars, structures, in subroutine and function calls.
module m
  implicit none
  type e
    integer :: stat = 0
    character(len=:), allocatable :: msg
  end type
contains
  subroutine s(x, y, z, w)
    real, optional :: x(:)
    integer, optional, intent(in) :: y
    integer, optional, intent(inout) :: z
    type(e), optional, intent(in) :: w
    print *, present(x), present(y), present(z), present(w)
    if (present(z)) z = z + 1
    if (present(w)) print *, w%stat, w%msg
  end subroutine
  pure logical function skipped(err) result(yes)
    type(e), intent(in), optional :: err
    yes = .false.
    if (present(err)) yes = err%stat == 77
  end function
  integer function total(v)
    integer, intent(in), optional :: v(:)
    total = -1
    if (present(v)) total = sum(v)
  end function
end module
program p
  use m
  implicit none
  real, allocatable :: a(:)
  integer, allocatable :: b, v(:)
  integer, pointer :: c => null()
  type(e), allocatable :: err
  type(e), pointer :: perr => null()
  call s(a, b, c, err)
  call s(w=perr)
  print *, skipped(err), total(v)
  allocate(a(2), b, c, err)
  b = 1; c = 2
  err%stat = 77; err%msg = 'skip'
  v = [1, 2, 3]
  call s(a, b, c, err)
  print *, c, skipped(err), total(v)
end program

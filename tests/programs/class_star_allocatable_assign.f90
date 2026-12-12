! Intrinsic assignment to an ALLOCATABLE CLASS(*) array: it takes the type,
! bounds and values of an array of intrinsic type, of another CLASS(*)
! array (whose objects of a derived type are copied, not shared) or of an
! array of derived type.
program class_star_allocatable_assign
  implicit none
  type :: pt
    integer :: x = 1
  end type
  class(*), allocatable :: a(:), b(:)
  type(pt) :: ps(3)
  integer :: z(0:1) = [8, 9]
  a = [1, 2, 3]
  call show(a)
  a = ['xy', 'zw']
  call show(a)
  b = a
  call show(b)
  a = [2.5d0]
  call show(a)
  a = z
  print *, lbound(a), ubound(a)
  call show(a)
  ps(2)%x = 7
  a = ps
  call show(a)
  b = a
  select type (a)
  type is (pt)
    a(1)%x = 100
  end select
  call show(a)
  call show(b)
contains
  subroutine show(v)
    class(*), intent(in) :: v(:)
    integer :: i
    select type (v)
    type is (integer); print *, 'integer', v
    type is (real(8)); print *, 'real', v
    type is (character(*)); print *, 'char ', v
    type is (pt); print *, 'pt', (v(i)%x, i = 1, size(v))
    end select
  end subroutine
end program

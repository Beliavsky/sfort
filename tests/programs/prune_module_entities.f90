! The backend leaves out what in a kept module nothing kept names: named
! constants (E, UNUSED_K), variables (SCRATCH), derived types (UNUSED_T),
! also from the module's PUBLIC list. Kept: N, named only in the bound of
! TABLE; PAIR, only the result type of MKPAIR; INNER, only a component's
! type; COUNTS, only in a NAMELIST.
module prune_module_entities_m
  implicit none
  private
  integer, parameter :: dp = kind(1d0), unused_k = 4
  real(dp), parameter :: pi = 3.141592653589793_dp, e = 2.718281828459045_dp
  integer, parameter :: n = 3
  real(dp) :: table(n) = [1, 2, 3], scratch(100)
  integer :: counts(2) = [5, 6]
  namelist /stats/ counts
  type inner
    integer :: k = 1
  end type inner
  type point
    real(dp) :: x, y
    type(inner) :: tag
  end type point
  type unused_t
    integer :: k
  end type unused_t
  type pair
    integer :: a, b
  end type pair
  public :: dp, pi, e, unused_k, table, point, area, mkpair, show
contains
  real(dp) function area(r)
    real(dp), intent(in) :: r
    area = pi*r*r
  end function area
  type(pair) function mkpair(i)
    integer, intent(in) :: i
    mkpair%a = i
    mkpair%b = 2*i
  end function mkpair
  subroutine show()
    write (*, nml=stats)
  end subroutine show
end module prune_module_entities_m
program main
  use prune_module_entities_m
  implicit none
  type(point) :: p
  p%x = 1
  p%y = 2
  print *, area(2.0_dp), sum(table), p%x + p%y, p%tag%k
  print *, mkpair(3)
  call show()
end program main
! EMIT-CONTAINS: ! sfort: 4 never referenced, left out (--verbose lists them, --keep-unused keeps them).
! EMIT-CONTAINS: integer, parameter :: dp = kind(1d0)
! EMIT-CONTAINS: real(dp), parameter :: pi = 3.141592653589793_dp
! EMIT-CONTAINS: real(dp) :: table(n) = [1, 2, 3]
! EMIT-CONTAINS: type :: pair
! EMIT-CONTAINS: type :: inner
! EMIT-CONTAINS: integer :: counts(2) = [5, 6]
! EMIT-CONTAINS: public :: dp, pi, table, point, area, mkpair, show
! EMIT-LACKS: unused_k
! EMIT-LACKS: scratch
! EMIT-LACKS: unused_t
! EMIT-LACKS: :: e

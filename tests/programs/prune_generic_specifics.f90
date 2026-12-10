! Specific procedures of generic interfaces that no reference resolves to,
! which --emit-fortran and --compile leave out (an interface left with none
! goes too, also from PUBLIC lists): a generic function, a generic
! subroutine, an operator, one renamed in USE ONLY, one never referenced.
module prune_generic_m
  implicit none
  private
  public :: sz, show, operator(.twice.), unused_gen, half
  type, public :: pt
    real :: x = 0
  end type
  interface sz
    module procedure sz_int, sz_real, sz_char
  end interface
  interface show
    module procedure show_int, show_real
  end interface
  interface operator(.twice.)
    module procedure twice_int, twice_pt
  end interface
  interface unused_gen
    module procedure unused_a, unused_b
  end interface
  interface half
    module procedure half_real, half_int
  end interface
contains
  integer function sz_int(i)
    integer, intent(in) :: i
    sz_int = i
  end function
  integer function sz_real(r)
    real, intent(in) :: r
    sz_real = nint(r)
  end function
  integer function sz_char(c)
    character(*), intent(in) :: c
    sz_char = len(c)
  end function
  subroutine show_int(i)
    integer, intent(in) :: i
    print *, 'int', i
  end subroutine
  subroutine show_real(r)
    real, intent(in) :: r
    print *, 'real', r
  end subroutine
  integer function twice_int(i)
    integer, intent(in) :: i
    twice_int = 2*i
  end function
  type(pt) function twice_pt(p)
    type(pt), intent(in) :: p
    twice_pt%x = 2*p%x
  end function
  subroutine unused_a(i)
    integer, intent(in) :: i
  end subroutine
  subroutine unused_b(r)
    real, intent(in) :: r
  end subroutine
  real function half_real(r)
    real, intent(in) :: r
    half_real = r/2
  end function
  integer function half_int(i)
    integer, intent(in) :: i
    half_int = i/2
  end function
end module prune_generic_m

program prune_generic_specifics
  use prune_generic_m, only: sz, show, operator(.twice.), halve => half
  implicit none
  print *, sz(3), sz(2.6)
  call show(4)
  print *, .twice. 5
  print *, halve(3.0)
end program prune_generic_specifics

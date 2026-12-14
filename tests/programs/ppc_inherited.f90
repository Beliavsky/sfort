! A procedure pointer component of a parent type, called through an object
! of the extension (d%h(4) and d%base%h(5)), and through a TARGET dummy of
! the extension, whose component stays a procedure value (ASSOCIATED).
module ppc_inherited_m
  implicit none
  abstract interface
    pure integer function hfun(x)
      integer, intent(in) :: x
    end function hfun
  end interface
  type :: base
    integer, allocatable :: root
    procedure(hfun), nopass, pointer :: h => twice
  end type base
  type, extends(base) :: dict
    integer :: n = 0
  end type dict
contains
  pure integer function twice(x)
    integer, intent(in) :: x
    twice = 2*x
  end function twice
  pure integer function thrice(x)
    integer, intent(in) :: x
    thrice = 3*x
  end function thrice
  subroutine chk(tab)
    type(dict), intent(in), target :: tab
    if (.not. associated(tab%h)) error stop 'not associated'
    print *, tab%h(4), associated(tab%h, twice), associated(tab%h, thrice)
  end subroutine chk
end module ppc_inherited_m

program ppc_inherited
  use ppc_inherited_m
  implicit none
  type(dict) :: d
  print *, d%h(4), d%base%h(5)
  call chk(d)
  d%h => thrice
  call chk(d)
  nullify (d%h)
  print *, associated(d%h)
end program ppc_inherited

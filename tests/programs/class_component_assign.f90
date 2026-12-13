! Intrinsic assignment to a CLASS ALLOCATABLE component: from CLASS
! variables and dummies, and from a structure constructor of an extension.
module m
  type :: key_t
  end type
  type, extends(key_t) :: ikey
    integer :: v = 0
  end type
  type node
    class(key_t), allocatable :: key
  end type
contains
  subroutine set(n, k)
    type(node), intent(inout) :: n
    class(key_t), intent(in) :: k
    n%key = k
  end subroutine
end module
program p
  use m
  type(node) :: n
  class(key_t), allocatable :: a
  a = ikey(3)
  n%key = a
  call set(n, ikey(5))
  select type (x => n%key)
  type is (ikey)
    print *, x%v
  end select
  n%key = ikey(7)
  select type (x => n%key)
  type is (ikey)
    print *, x%v
  end select
end program

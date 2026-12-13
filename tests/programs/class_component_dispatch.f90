! Generic operator bindings to DEFERRED procedures applied to a CLASS
! ALLOCATABLE component of a structure dummy (dispatched), and polymorphic
! assignment of values of extended types to CLASS ALLOCATABLE components.
module m
  type, abstract :: key_t
  contains
    procedure(eq_i), deferred :: equals
    generic :: operator(==) => equals
  end type
  abstract interface
    pure logical function eq_i(k1, k2)
      import key_t
      class(key_t), intent(in) :: k1, k2
    end function
  end interface
  type, extends(key_t) :: ikey
    integer :: v = 0
  contains
    procedure :: equals => ieq
  end type
  type node
    class(key_t), allocatable :: key
  end type
contains
  pure logical function ieq(k1, k2)
    class(ikey), intent(in) :: k1
    class(key_t), intent(in) :: k2
    ieq = .false.
    select type (k2)
    type is (ikey)
      ieq = k1%v == k2%v
    end select
  end function
  logical function match(n, k)
    type(node), intent(in) :: n
    class(key_t), intent(in) :: k
    match = n%key == k
  end function
end module
program p
  use m
  type(node) :: n
  class(key_t), allocatable :: a
  n%key = ikey(3)
  a = ikey(3)
  print *, match(n, a), a == n%key
  a = ikey(4)
  print *, match(n, a)
end program

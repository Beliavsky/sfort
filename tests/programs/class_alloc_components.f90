! CLASS objects of an extended type with an ALLOCATABLE array component:
! SOURCE= copies, polymorphic assignment, type-bound calls and SELECT TYPE,
! and ALLOCATE of a CLASS pointer with a polymorphic SOURCE=.
module m
  type, abstract :: key_t
  contains
    procedure(eq_i), deferred :: equals
  end type
  abstract interface
    pure logical function eq_i(k1, k2)
      import key_t
      class(key_t), intent(in) :: k1, k2
    end function
  end interface
  type, extends(key_t) :: ikey
    integer, allocatable :: value(:)
  contains
    procedure :: equals => ieq
  end type
contains
  pure logical function ieq(k1, k2)
    class(ikey), intent(in) :: k1
    class(key_t), intent(in) :: k2
    ieq = .false.
    select type (k2)
    type is (ikey)
      if (.not. (allocated(k1%value) .and. allocated(k2%value))) return
      if (size(k1%value) /= size(k2%value)) return
      ieq = all(k1%value == k2%value)
    end select
  end function
  function make(v) result(k)
    integer, intent(in) :: v(:)
    type(ikey) :: k
    k%value = v
  end function
end module
program p
  use m
  class(key_t), allocatable :: a, b, c
  class(key_t), pointer :: pk
  type(ikey) :: t
  allocate(a, source=make([1, 2, 3]))
  allocate(b, source=make([1, 2, 3]))
  c = a
  print *, a%equals(b), a%equals(c)
  select type (c)
  type is (ikey)
    c%value(3) = 4
    print *, c%value
  end select
  print *, a%equals(c)
  allocate(pk, source=a)
  t = make([5])
  deallocate(b)
  allocate(b, source=t)
  print *, pk%equals(a), b%equals(a)
  select type (b)
  type is (ikey)
    print *, size(b%value), b%value
  end select
  deallocate(pk)
end program

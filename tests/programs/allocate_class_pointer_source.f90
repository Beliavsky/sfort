! ALLOCATE of an undefined CLASS pointer with SOURCE= a CLASS ALLOCATABLE.
module m
  type :: key_t
  end type
  type, extends(key_t) :: ikey
    integer :: value = 0
  end type
end module
program p
  use m
  class(key_t), allocatable :: a
  class(key_t), pointer :: pk
  allocate(ikey :: a)
  allocate(pk, source=a)
  select type (pk)
  type is (ikey)
    print *, pk%value
  end select
end program

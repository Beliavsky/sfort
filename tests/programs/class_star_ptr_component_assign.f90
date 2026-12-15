! Assigning a structure with a CLASS(*) POINTER component copies its
! association, not its target; ASSOCIATED with a CLASS(*) target.
module cs2m
  implicit none
  type :: cont_t
    class(*), pointer :: sp => null()
  end type
contains
  function make(value) result(c)
    class(*), pointer, intent(in) :: value
    type(cont_t) :: c
    c%sp => value
  end function
end module
program p
  use cs2m
  class(*), pointer :: obj
  type(cont_t) :: a, b
  allocate (obj, source=5)
  a = make(obj)
  b = a
  select type (obj)
  type is (integer)
    obj = 6
  end select
  select type (v => a%sp)
  type is (integer)
    print *, v
  end select
  select type (v => b%sp)
  type is (integer)
    print *, v
  end select
  print *, associated(a%sp, obj), associated(b%sp, obj)
end program

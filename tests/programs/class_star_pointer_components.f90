! CLASS(*) POINTER components and variables pointing to CLASS(*) objects
! (ALLOCATABLE variables and components, other pointers): the same object,
! changes through either seen by both; null(), NULLIFY, ASSOCIATED,
! ALLOCATED of a CLASS(*) component of a structure dummy, and objects in a
! heap, whose CLASS(*) components start unallocated and null.
module m
  type box
    class(*), allocatable :: d
    class(*), pointer :: p => null()
  end type
  type pt
    integer :: x = 1, y = 2
  end type
contains
  subroutine show(b)
    type(box), intent(in), target :: b
    class(*), pointer :: x
    if (allocated(b%d)) then
      x => b%d
    else
      x => b%p
    end if
    if (.not. associated(x)) then
      print *, 'null'
      return
    end if
    select type (x)
    type is (integer)
      print *, 'int', x
    type is (real)
      print *, 'real', x
    type is (character(*))
      print *, 'char ', x
    type is (pt)
      print *, 'pt', x%x, x%y
    end select
  end subroutine
end module
program p
  use m
  type(box), target :: b1, b2, b3
  type(box), pointer :: bp
  class(*), allocatable, target :: a
  class(*), pointer :: q, q2
  b1%d = 3
  b2%d = 'hello'
  allocate(b3%d, source=pt(5, 6))
  call show(b1); call show(b2); call show(b3)
  a = 2.5
  b1%p => a
  deallocate(b1%d)
  call show(b1)
  q => b1%p
  select type (q)
  type is (real)
    q = 7.5
  end select
  call show(b1)
  select type (a)
  type is (real)
    print *, a
  end select
  print *, associated(q), associated(b2%p)
  q2 => q
  print *, associated(q2)
  b1%p => null()
  call show(b1)
  allocate(bp)
  bp%p => b3%d
  call show(bp)
  nullify(q2)
  print *, associated(q2)
end program

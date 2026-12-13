! Pointers into objects allocated through pointers stay valid when their
! heap grows (and its storage moves): a pointer kept from a TARGET dummy
! given a component, the same in a recursive procedure whose deeper calls
! grow the heap, and a TYPE IS associate name of a CLASS(*) value.
module mhp
  implicit none
  type :: node
    integer :: v = 0
    character(:), allocatable :: s
    type(node), pointer :: next => null()
  end type
  integer, pointer :: kept => null()
contains
  subroutine keep(x)
    integer, target :: x
    kept => x
  end subroutine
  subroutine make(n)
    integer, intent(in) :: n
    type(node), pointer :: q
    integer :: i
    do i = 1, n
      allocate (q)
      q%v = -i
      q%s = 'x'
    end do
  end subroutine
  recursive subroutine rec(p, depth)
    type(node), pointer :: p
    integer, intent(in) :: depth
    integer, pointer :: here
    call keep(p%v)
    here => kept
    if (depth > 0) then
      call make(200)
      call rec(p%next, depth - 1)
    end if
    here = here + 100*depth
  end subroutine
end module
program hp
  use mhp
  implicit none
  type(node), pointer :: head, t
  class(*), allocatable :: a
  class(*), pointer :: c
  integer :: i
  allocate (head)
  head%v = 1
  call keep(head%v)
  call make(1000)
  kept = kept + 10
  print *, head%v
  allocate (head%next)
  allocate (head%next%next)
  head%next%v = 2
  head%next%next%v = 3
  call rec(head, 2)
  t => head
  do while (associated(t))
    print *, t%v
    t => t%next
  end do
  a = 5
  select type (w => a)
  type is (integer)
    do i = 1, 1000
      allocate (c, source=i)
    end do
    w = w + 1
  end select
  select type (a)
  type is (integer)
    print *, a
  end select
end program

! TARGET structure dummies whose CLASS(*), POINTER and ALLOCATABLE CLASS
! components are pointers to the actual's: ALLOCATED, ASSOCIATED, SELECT
! TYPE, ALLOCATE, DEALLOCATE, assignment and pointer chains through them.
module m
  implicit none
  type :: node_t
    integer :: n = 0
    type(node_t), pointer :: next => null()
  end type
  type :: base_t
    integer :: k = 1
  end type
  type, extends(base_t) :: ext_t
    real :: r = 2.5
  end type
  type :: box_t
    integer :: tag = 0
    class(*), allocatable :: value
    type(node_t), pointer :: head => null()
    class(base_t), allocatable :: obj
  end type
contains
  subroutine show(b)
    type(box_t), intent(in), target :: b
    print *, 'tag', b%tag, allocated(b%value), associated(b%head), allocated(b%obj)
    if (allocated(b%value)) then
      select type (v => b%value)
      type is (integer)
        print *, 'integer', v
      type is (character(*))
        print *, 'character ', v
      class default
        print *, 'other'
      end select
    end if
    if (associated(b%head)) then
      print *, 'head', b%head%n
      if (associated(b%head%next)) print *, 'next', b%head%next%n
    end if
    if (allocated(b%obj)) then
      select type (o => b%obj)
      type is (ext_t)
        print *, 'ext', o%k, o%r
      class default
        print *, 'base', o%k
      end select
    end if
  end subroutine
  subroutine fill(b)
    type(box_t), intent(inout), target :: b
    type(node_t), pointer :: p
    b%tag = b%tag + 1
    if (allocated(b%value)) deallocate (b%value)
    allocate (b%value, source=42)
    allocate (p)
    p%n = 7
    p%next => b%head
    b%head => p
    if (.not. allocated(b%obj)) then
      allocate (ext_t :: b%obj)
    else
      b%obj%k = b%obj%k + 10
    end if
  end subroutine
  subroutine change(b)
    type(box_t), intent(inout), target :: b
    b%value = 'text'
    b%head%n = b%head%n * 2
    deallocate (b%obj)
    allocate (base_t :: b%obj)
    b%obj%k = 99
  end subroutine
end module
program p
  use m
  implicit none
  type(box_t) :: x
  call show(x)
  call fill(x)
  call show(x)
  call fill(x)
  call show(x)
  call change(x)
  call show(x)
end program

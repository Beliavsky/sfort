! The ALLOCATABLE components of derived type of a TARGET structure dummy
! (pointers to the actual's) passed on to ALLOCATABLE dummies, which read
! them or allocate them (yaftree's dict_get_ptr passes tab%root so).
module tdac
  implicit none
  type :: node_t
    integer :: v = 0
    type(node_t), allocatable :: left
  end type
  type :: base_t
    integer :: k = 1
  end type
  type, extends(base_t) :: ext_t
    integer :: e = 2
  end type
  type :: tree_t
    type(node_t), allocatable :: root
    class(base_t), allocatable :: obj
  end type
contains
  recursive integer function depth(node) result(d)
    type(node_t), allocatable, intent(in), target :: node
    if (.not. allocated(node)) then
      d = 0
    else
      d = 1 + depth(node%left)
    end if
  end function
  recursive subroutine add(node, v)
    type(node_t), allocatable, intent(inout) :: node
    integer, intent(in) :: v
    if (.not. allocated(node)) then
      allocate (node)
      node%v = v
    else
      call add(node%left, v)
    end if
  end subroutine
  subroutine make(o, ext)
    class(base_t), allocatable, intent(out) :: o
    logical, intent(in) :: ext
    if (ext) then
      allocate (ext_t :: o)
    else
      allocate (base_t :: o)
    end if
    o%k = 7
  end subroutine
  subroutine grow(t, v)
    type(tree_t), intent(inout), target :: t
    integer, intent(in) :: v
    call add(t%root, v)
    call make(t%obj, mod(v, 2) == 0)
  end subroutine
  integer function tree_depth(t)
    type(tree_t), intent(in), target :: t
    tree_depth = depth(t%root)
  end function
end module
program p
  use tdac
  implicit none
  type(tree_t) :: t
  integer :: i
  print *, tree_depth(t)
  do i = 1, 3
    call grow(t, i)
    print *, tree_depth(t), t%root%v, t%obj%k
    select type (o => t%obj)
    type is (ext_t)
      print *, 'ext', o%e
    class default
      print *, 'base'
    end select
  end do
end program

! A recursive ALLOCATABLE component, node%lo of type(tnode), passed to an
! ALLOCATABLE dummy of the type (a binary tree, as yaftree builds one).
module trm
implicit none
type :: tnode
  type(tnode), allocatable :: lo, hi
  integer :: key = 0
end type
contains
recursive subroutine insert(node, k)
  type(tnode), intent(inout), allocatable :: node
  integer, intent(in) :: k
  if (.not. allocated(node)) then
    allocate (node)
    node%key = k
    return
  end if
  if (k < node%key) then
    call insert(node%lo, k)
  else
    call insert(node%hi, k)
  end if
end subroutine
recursive subroutine walk(node)
  type(tnode), intent(in), allocatable :: node
  if (.not. allocated(node)) return
  call walk(node%lo)
  print *, node%key
  call walk(node%hi)
end subroutine
end module
program alloc_component_recursive_dummy
use trm
implicit none
type(tnode), allocatable :: root
integer :: i
do i = 1, 6
  call insert(root, mod(i*7, 10))
end do
call walk(root)
end program alloc_component_recursive_dummy

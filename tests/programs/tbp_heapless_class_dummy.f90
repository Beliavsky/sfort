! Bindings of a type without a heap (its ALLOCATABLE array component has
! CLASS components), whose CLASS dummy is passed as its components: the
! first of them is a handle, which is not the passed object.
module hm
  implicit none
  type :: key_t
    integer :: k = 0
  end type
  type :: node_t
    class(key_t), allocatable :: key
    integer :: v = 0
  end type
  type :: tbl_t
    type(node_t), allocatable :: buckets(:)
  contains
    procedure :: init
    procedure :: count
  end type
contains
  subroutine init(tbl, n)
    class(tbl_t), intent(inout) :: tbl
    integer, intent(in) :: n
    allocate (tbl%buckets(n))
    tbl%buckets%v = 3
  end subroutine
  integer function count(tbl)
    class(tbl_t), intent(in) :: tbl
    count = sum(tbl%buckets%v)
  end function
end module
program p
  use hm
  type(tbl_t) :: t
  call t%init(4)
  print *, t%count()
end program

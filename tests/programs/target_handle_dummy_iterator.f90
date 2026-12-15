! A pointer to a TARGET dummy whose type has an ALLOCATABLE array component
! of structures with CLASS and POINTER components (fhash's iterator), the
! dummy passed as its object's handle; the actual, a main-program variable
! without TARGET, held in a heap, so that the pointer stays associated
! with it after the call, as with compilers that pass by reference.
module itm
  implicit none
  type :: key_t
    integer :: k = 0
  end type
  type :: node_t
    class(key_t), allocatable :: key
    integer :: v = 0
    type(node_t), pointer :: next => null()
  end type
  type :: tbl_t
    type(node_t), allocatable :: buckets(:)
  contains
    procedure :: set => tbl_set
  end type
  type :: iter_t
    type(tbl_t), pointer :: tbl => null()
    integer :: bucket = 1
  contains
    procedure :: next => iter_next
  end type
  interface iter_t
    module procedure iter_init
  end interface
contains
  subroutine tbl_set(tbl, k, v)
    class(tbl_t), intent(inout) :: tbl
    integer, intent(in) :: k, v
    integer :: i
    if (.not. allocated(tbl%buckets)) allocate (tbl%buckets(4))
    i = mod(k, 4) + 1
    if (.not. allocated(tbl%buckets(i)%key)) allocate (tbl%buckets(i)%key)
    tbl%buckets(i)%key%k = k
    tbl%buckets(i)%v = v
  end subroutine
  function iter_init(tbl) result(iter)
    type(tbl_t), intent(in), target :: tbl
    type(iter_t) :: iter
    iter%tbl => tbl
  end function
  logical function iter_next(iter, k, v) result(found)
    class(iter_t), intent(inout) :: iter
    integer, intent(out) :: k, v
    found = .false.
    if (.not. associated(iter%tbl)) return
    do while (.not. found)
      if (iter%bucket > size(iter%tbl%buckets)) return
      if (allocated(iter%tbl%buckets(iter%bucket)%key)) then
        found = .true.
        k = iter%tbl%buckets(iter%bucket)%key%k
        v = iter%tbl%buckets(iter%bucket)%v
      end if
      iter%bucket = iter%bucket + 1
    end do
  end function
end module
program p
  use itm
  type(tbl_t) :: tbl
  type(iter_t) :: iter
  integer :: k, v
  call tbl%set(5, 50)
  call tbl%set(2, 20)
  call tbl%set(7, 70)
  iter = iter_t(tbl)
  do while (iter%next(k, v))
    print *, k, v
  end do
  call tbl%set(4, 40)
  iter%bucket = 1
  do while (iter%next(k, v))
    print *, k, v
  end do
end program

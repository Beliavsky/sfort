! A pointer dummy without INTENT passed on to a procedure that associates
! it (fhash's get_data): the caller's pointer is changed, so it is copied
! back, also when the pointer's type is held in a heap.
module cm1
  implicit none
  type :: cont_t
    class(*), allocatable :: sd
    class(*), pointer :: sp => null()
  contains
    procedure :: has => cont_has
    procedure :: get => cont_get
  end type
  type :: node_t
    integer :: key = 0
    type(cont_t) :: value
    type(node_t), pointer :: next => null()
  end type
  type :: tbl_t
    type(node_t), allocatable :: buckets(:)
  contains
    procedure :: set => tbl_set
    procedure :: get => tbl_get
  end type
contains
  logical function cont_has(c)
    class(cont_t), intent(in) :: c
    cont_has = allocated(c%sd) .or. associated(c%sp)
  end function
  subroutine cont_get(c, i)
    class(cont_t), intent(in), target :: c
    integer, intent(out) :: i
    class(*), pointer :: d
    i = -1
    if (.not. c%has()) return
    d => c%sd
    select type (d)
    type is (integer)
      i = d
    end select
  end subroutine
  recursive subroutine push(node, key, v)
    type(node_t), intent(inout) :: node
    integer, intent(in) :: key, v
    if (node%key == 0 .or. node%key == key) then
      node%key = key
      if (allocated(node%value%sd)) deallocate (node%value%sd)
      allocate (node%value%sd, source=v)
    else
      if (.not. associated(node%next)) allocate (node%next)
      call push(node%next, key, v)
    end if
  end subroutine
  recursive subroutine find(node, key, data, found)
    type(node_t), intent(in), target :: node
    integer, intent(in) :: key
    type(cont_t), pointer, intent(out) :: data
    logical, intent(out) :: found
    data => null()
    found = .false.
    if (node%key == key) then
      found = .true.
      data => node%value
    else if (associated(node%next)) then
      call find(node%next, key, data, found)
    end if
  end subroutine
  subroutine tbl_set(tbl, key, v)
    class(tbl_t), intent(inout) :: tbl
    integer, intent(in) :: key, v
    if (.not. allocated(tbl%buckets)) allocate (tbl%buckets(3))
    call push(tbl%buckets(mod(key, 3) + 1), key, v)
  end subroutine
  subroutine get_data(tbl, key, data, stat)
    class(tbl_t), intent(in) :: tbl
    integer, intent(in) :: key
    type(cont_t), pointer :: data
    integer, intent(out) :: stat
    logical :: found
    stat = 0
    call find(tbl%buckets(mod(key, 3) + 1), key, data, found)
    if (.not. found) stat = 1
  end subroutine
  subroutine tbl_get(tbl, key, i, stat)
    class(tbl_t), intent(in) :: tbl
    integer, intent(in) :: key
    integer, intent(out) :: i, stat
    type(cont_t), pointer :: data
    call get_data(tbl, key, data, stat)
    if (stat /= 0) then
      i = 0
      return
    end if
    call data%get(i)
  end subroutine
end module
program p
  use cm1
  type(tbl_t) :: t
  integer :: i, st, k
  do k = 1, 7
    call t%set(k, 10*k)
  end do
  call t%set(4, 99)
  do k = 0, 8
    call t%get(k, i, st)
    print *, k, i, st
  end do
end program

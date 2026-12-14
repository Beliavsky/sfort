! The storage of an ALLOCATABLE component of an object in a heap (a box),
! freed and then reused for a component of another type and rank: a
! CHARACTER(:) array's box reused for an INTEGER rank-2 array (as
! fortranDF's destroy and new do with headers and type_loc).
module box_reuse_m
  implicit none
  type :: frame
    integer :: n = 0
    integer, allocatable :: tl(:,:)
    character(len=:), allocatable :: heads(:)
  contains
    procedure :: destroy => fdestroy
    procedure :: add => fadd
  end type frame
contains
  subroutine fdestroy(this)
    class(frame), intent(inout) :: this
    if (allocated(this%tl)) deallocate (this%tl)
    if (allocated(this%heads)) deallocate (this%heads)
    this%n = 0
  end subroutine fdestroy
  subroutine fadd(this, k, h)
    class(frame), intent(inout) :: this
    integer, intent(in) :: k
    character(*), intent(in), optional :: h
    integer, allocatable :: t(:,:)
    this%n = this%n + 1
    if (allocated(this%tl)) then
      allocate (t(size(this%tl, 1) + 1, 2))
      t(1:size(this%tl, 1), :) = this%tl
      t(size(t, 1), :) = [k, this%n]
      this%tl = t
    else
      allocate (this%tl(1, 2))
      this%tl(1, :) = [k, this%n]
    end if
    if (present(h)) then
      allocate (character(len=8) :: this%heads(1))
      this%heads(1) = h
    end if
  end subroutine fadd
end module box_reuse_m

program box_reuse
  use box_reuse_m
  implicit none
  type(frame) :: f
  call f%add(1, 'index')
  print *, f%n, shape(f%tl), f%tl, allocated(f%heads)
  call f%destroy()
  call f%add(7)
  call f%add(8)
  print *, f%n, shape(f%tl), f%tl, allocated(f%heads)
end program box_reuse

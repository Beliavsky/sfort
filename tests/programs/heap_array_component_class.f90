! A type whose ALLOCATABLE array component's elements have a CLASS
! ALLOCATABLE component and a POINTER component (fhash's table): such a
! structure, a pointer to one, ALLOCATE through the pointer, and a copy,
! whose keys are its own.
module bm
  implicit none
  type :: key_t
    integer :: k = 0
  end type
  type, extends(key_t) :: key2_t
    integer :: k2 = 5
  end type
  type :: node_t
    class(key_t), allocatable :: key
    integer :: v = 0
    type(node_t), pointer :: next => null()
  end type
  type :: tbl_t
    type(node_t), allocatable :: buckets(:)
  end type
contains
  subroutine show(t)
    type(tbl_t), intent(in) :: t
    integer :: i
    do i = 1, size(t%buckets)
      if (allocated(t%buckets(i)%key)) then
        select type (k => t%buckets(i)%key)
        type is (key2_t)
          print *, i, 'key2', k%k, k%k2, t%buckets(i)%v, associated(t%buckets(i)%next)
        class default
          print *, i, 'key', k%k, t%buckets(i)%v, associated(t%buckets(i)%next)
        end select
      else
        print *, i, 'none', t%buckets(i)%v
      end if
    end do
  end subroutine
end module
program p
  use bm
  implicit none
  type(tbl_t), target :: t
  type(tbl_t), pointer :: q
  type(tbl_t), allocatable :: c
  type(key_t) :: k1
  allocate (t%buckets(3))
  k1%k = 7
  allocate (t%buckets(2)%key, source=k1)
  allocate (key2_t :: t%buckets(3)%key)
  t%buckets(3)%key%k = 9
  t%buckets(1)%v = 4
  allocate (t%buckets(1)%next)
  call show(t)
  q => t
  print *, allocated(q%buckets(2)%key), allocated(q%buckets(1)%key), associated(q%buckets(1)%next)
  q%buckets(1)%v = 40
  call show(q)
  allocate (q)
  allocate (q%buckets(2))
  k1%k = 1
  allocate (q%buckets(2)%key, source=k1)
  call show(q)
  c = t
  t%buckets(2)%key%k = -1
  call show(c)
  deallocate (q)
end program

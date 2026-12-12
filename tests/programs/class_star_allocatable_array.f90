! ALLOCATABLE arrays of CLASS(*): ALLOCATE with a type-spec (intrinsic or
! derived), SOURCE= and MOLD=, with bounds or the source's; ALLOCATED,
! SIZE, bounds and STORAGE_SIZE; SELECT TYPE; DEALLOCATE and allocation with
! another type; ALLOCATABLE CLASS(*) dummies (INTENT(OUT) too), MOVE_ALLOC,
! and the array passed to CLASS(*) array and scalar dummies.
module class_star_allocatable_array_m
  implicit none
  type :: pt
    integer :: x = -1, y = -2
  end type
  class(*), allocatable :: saved(:)
contains
  subroutine show(v)
    class(*), intent(in) :: v(:)
    integer :: i
    select type (v)
    type is (integer)
      print *, 'integer', v
    type is (real)
      print *, 'real', v
    type is (character(len=*))
      print *, 'character', len(v), '[', v, ']'
    type is (logical)
      print *, 'logical', v
    type is (pt)
      print *, 'pt', (v(i)%x, v(i)%y, i = 1, size(v))
    class default
      print *, 'other'
    end select
  end subroutine
  subroutine one(e)
    class(*), intent(in) :: e
    select type (e)
    type is (integer); print *, 'one integer', e
    type is (pt); print *, 'one pt', e%x
    end select
  end subroutine
  subroutine make(v, n)
    class(*), allocatable, intent(out) :: v(:)
    integer, intent(in) :: n
    integer :: i
    allocate (v, source=[(10*i, i = 1, n)])
  end subroutine
  subroutine grow(v)
    class(*), allocatable, intent(inout) :: v(:)
    select type (v)
    type is (integer)
      v(1) = v(1) + 1
    end select
  end subroutine
end module

program class_star_allocatable_array
  use class_star_allocatable_array_m
  implicit none
  class(*), allocatable :: a(:), b(:)
  type(pt) :: ps(2)
  print *, allocated(a)
  allocate (integer :: a(0:2))
  print *, allocated(a), size(a), lbound(a), ubound(a), storage_size(a)
  select type (a)
  type is (integer)
    a = [5, 6, 7]
  end select
  call show(a)
  call one(a(1))
  deallocate (a)
  allocate (a, source=[1.5, 2.5])
  call show(a)
  print *, storage_size(a)
  deallocate (a)
  allocate (a(3), source='ab')
  call show(a)
  deallocate (a)
  allocate (character(len=4) :: a(2))
  select type (a)
  type is (character(len=*))
    a = ['wxyz', 'pq  ']
  end select
  call show(a)
  deallocate (a)
  allocate (pt :: a(2))
  call show(a)
  call one(a(2))
  deallocate (a)
  ps(2)%x = 9
  allocate (a, source=ps)
  call show(a)
  allocate (b, mold=[.true., .false., .true.])
  print *, size(b)
  deallocate (b)
  call make(b, 3)
  call show(b)
  call grow(b)
  call show(b)
  call move_alloc(b, saved)
  print *, allocated(b), allocated(saved)
  call show(saved)
end program

! MOVE_ALLOC to a CLASS(*) scalar from an ALLOCATABLE scalar of derived type
! is not supported yet.
program move_alloc_class_star_derived
  type :: t
    integer :: k
  end type t
  type(t), allocatable :: a
  class(*), allocatable :: u
  allocate (a)
  call move_alloc(a, u)
end program move_alloc_class_star_derived
! EXPECT-EXIT: 1
! EXPECT-STDERR: move_alloc_class_star_derived.f90:10:19: error: MOVE_ALLOC to a CLASS(*) scalar from this is not supported yet; give an ALLOCATABLE scalar of intrinsic type or CLASS(*)

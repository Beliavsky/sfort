! MOVE_ALLOC of arrays of different derived types.
program move_alloc_derived_arrays_type
  type :: t
    integer :: k
  end type t
  type :: u
    integer :: k
  end type u
  type(t), allocatable :: a(:)
  type(u), allocatable :: b(:)
  call move_alloc(a, b)
end program move_alloc_derived_arrays_type
! EXPECT-EXIT: 1
! EXPECT-STDERR: move_alloc_derived_arrays_type.f90:11:3: error: the arguments of MOVE_ALLOC must have the same type, kind and rank

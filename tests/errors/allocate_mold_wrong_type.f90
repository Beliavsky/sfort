program p
type :: t
  integer :: i
end type
type :: u
  integer :: j
end type
type(t), allocatable :: b
type(u) :: m
allocate (b, mold=m)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: allocate_mold_wrong_type.f90:10:11: error: MOLD= must have the type of the object allocated

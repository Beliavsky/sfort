program p
  type t
    character(len=:), allocatable :: s
  end type
  type(t), allocatable :: a(:,:)
  type(t) :: b(3)
  allocate(a, source=b)
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_source_dt_rank.f90:7:12: error: SOURCE= or MOLD= for the array "a" must have its rank, when no bounds are given

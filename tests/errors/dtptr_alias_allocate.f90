program p
  type t
    integer, allocatable :: v(:)
  end type
  type(t), target :: a(3)
  type(t), pointer :: q
  q => a(2)
  allocate (q)
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtptr_alias_allocate.f90:8:13: error: pointer "q" points to elements of "a", so it cannot be allocated or deallocated (not supported yet)

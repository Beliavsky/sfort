program p
  type box
    class(*), allocatable :: d
  end type
  type(box) :: b
  class(*), allocatable, target :: a
  a = 1
  b%d => a
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_ptr_assign_allocatable.f90:8:5: error: the left side of => must be a pointer

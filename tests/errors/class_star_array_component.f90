program class_star_array_component
  implicit none
  type box
    class(*), allocatable :: v(:)
  end type
  type(box) :: b
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_array_component.f90:4:30: error: array components of CLASS(*) are not supported yet

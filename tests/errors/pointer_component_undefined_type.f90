! A POINTER component may name a type defined later, but the type must be
! defined in the scoping unit.
program pointer_component_undefined_type
  implicit none
  type :: a
    integer :: n
    type(zz), pointer :: p => null()
  end type a
  type(a) :: x
  x%n = 1
end program pointer_component_undefined_type
! EXPECT-EXIT: 1
! EXPECT-STDERR: pointer_component_undefined_type.f90:7:5: error: "zz" is not a derived type

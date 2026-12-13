program p
  type t
    character(:), pointer :: name => null()
  end type
  character(5), target :: s = 'hello'
  type(t) :: x
  x%name => s
  print *, x%name
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: char_pointer_deferred_component.f90:3:5: error: POINTER components of deferred-length CHARACTER are not supported yet

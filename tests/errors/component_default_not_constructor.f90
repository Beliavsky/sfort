program p
  type c
    integer :: k = 1
  end type
  type(c), parameter :: c0 = c(4)
  type h
    type(c) :: x = c0
  end type
  type(h) :: y
  print *, y%x%k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: component_default_not_constructor.f90:7:20: error: default values of component "x" other than structure constructors of type(c) are not supported yet

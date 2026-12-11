module m
    implicit none
    type :: t
        integer :: n = 0
    contains
        procedure :: get
    end type t
contains
    integer function get(self)
        class(t), intent(in) :: self
        get = self%n
    end function get
end module m
program p
    use m
    implicit none
    type(t) :: x(3)
    print *, x%get()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_array_object.f90:18:16: error: type-bound procedures of arrays of objects are not supported yet, unless ELEMENTAL; call it for each element

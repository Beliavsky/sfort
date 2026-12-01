module m
    implicit none
    type :: base
        integer :: v = 0
    contains
        procedure :: get
    end type base
    type, extends(base) :: child
        integer :: w = 0
    end type child
    type :: other
        integer :: q = 0
    end type other
contains
    integer function get(self)
        class(base), intent(in) :: self
        get = self%v
    end function get
end module m
module m3
    use m
    type, extends(base) :: dup
        integer :: v
    end type dup
end module m3
program p
    implicit none
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: poly_component_inherited_twice.f90:23:20: error: component "v" is already a component of the parent type

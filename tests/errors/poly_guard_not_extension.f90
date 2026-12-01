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
program p
    use m
    implicit none
    class(base), allocatable :: b
    allocate (b)
    select type (b)
    type is (other)
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: poly_guard_not_extension.f90:26:5: error: type(other) does not extend type(base)

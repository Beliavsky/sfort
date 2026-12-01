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
module m2
    use m
    implicit none
    type, extends(base) :: odd
    contains
        procedure :: get => odd_get
    end type odd
contains
    integer function odd_get(self, extra)
        class(odd), intent(in) :: self
        integer, intent(in) :: extra
        odd_get = extra
    end function odd_get
    subroutine use_it(x)
        class(base), intent(in) :: x
        print *, x%get()
    end subroutine use_it
end module m2
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: poly_override_interface.f90:28:5: error: "odd_get" overrides "get" but has a different interface

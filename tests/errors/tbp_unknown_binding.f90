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
    type(t) :: x
    print *, x%size()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_unknown_binding.f90:18:16: error: type(t) has no component "size"

module m
    implicit none
    type :: t
        integer :: n = 0
    contains
        procedure :: get
    end type t
contains
    integer function get(self)
        type(t), intent(in) :: self
        get = self%n
    end function get
end module m
program p
    use m
    implicit none
    type(t) :: x
    print *, x%get()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: tbp_type_not_class.f90:18:16: error: the passed-object argument "self" of "get" must be declared CLASS(t), not TYPE(t)

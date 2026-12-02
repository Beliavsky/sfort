module m
    implicit none
    type :: t
        private
        integer :: hidden = 1
    end type t
end module m
program p
    use m
    implicit none
    type(t) :: x
    print *, x%hidden
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: private_statement_component.f90:12:16: error: component "hidden" of type(t) is PRIVATE to its module

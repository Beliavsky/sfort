module m
    implicit none
    type, abstract :: a
        integer :: v
    end type a
end module m
program p
    use m
    implicit none
    type(a) :: x
    x = a(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: poly_abstract_ctor.f90:11:9: error: an ABSTRACT type has no structure constructor

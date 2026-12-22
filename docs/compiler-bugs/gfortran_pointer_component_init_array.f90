! gfortran 17: an object of a type whose array POINTER component is
! initialized with an array target (=> table, F2008) crashes the program.
module m
    implicit none
    real, target :: table(4) = [1.0, 2.0, 3.0, 4.0]
    type t
        real, pointer :: row(:) => table
    end type t
end module m

program p
    use m
    implicit none
    type(t) :: x
    print *, size(x%row), x%row(3)
end program p

module m
    implicit none
    abstract interface
        real function rf(x)
            real, intent(in) :: x
        end function rf
    end interface
    type :: t
        procedure(rf), pointer :: f => null()
    end type t
contains
    real function sq(x)
        real, intent(in) :: x
        sq = x * x
    end function sq
end module m
program p
    use m
    implicit none
    type(t) :: a
    a%f => sq
    print *, a%f(2.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ppc_pass_no_object.f90:22:16: error: the first argument of the interface of procedure pointer component "f" must be CLASS(t), or the component NOPASS

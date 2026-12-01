module m
    implicit none
    abstract interface
        real function rf(x)
            real, intent(in) :: x
        end function rf
    end interface
end module m
program p
    use m
    implicit none
    procedure(rf), pointer :: f => null()
    print *, f(1.0)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: proc_ptr_unassociated.f90:13:14: error: procedure "f" is called but is not associated with a procedure

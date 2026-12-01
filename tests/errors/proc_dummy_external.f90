module m
    implicit none
contains
    real function apply(f, x)
        real, external :: f
        real, intent(in) :: x
        apply = f(x)
    end function apply
end module m
program p
    use m
    implicit none
    print *, 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: proc_dummy_external.f90:5:27: error: dummy procedure "f" needs an explicit interface: declare it with PROCEDURE(interface) or in an interface block (implicit interfaces are not supported yet)

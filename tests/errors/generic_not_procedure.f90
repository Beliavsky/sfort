module m
    implicit none
    integer :: v
    interface g
        module procedure v
    end interface
end module m
program p
    use m
    print *, g(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: generic_not_procedure.f90:4:5: error: "v" in generic interface "g" is not a procedure

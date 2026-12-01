module m
    interface
        module procedure a
    end interface
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: generic_module_procedure_unnamed.f90:3:9: error: MODULE PROCEDURE needs a generic interface, as in INTERFACE name

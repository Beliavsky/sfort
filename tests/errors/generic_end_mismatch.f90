module m
    interface g
    end interface h
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: generic_end_mismatch.f90:3:20: error: END INTERFACE does not name this interface

module m
    implicit none
    private
    public
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: access_default_twice.f90:4:5: error: the default accessibility of the module is given twice

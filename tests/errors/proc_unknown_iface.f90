program p
    implicit none
    procedure(nothing), pointer :: f => null()
    print *, associated(f)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: proc_unknown_iface.f90:3:36: error: "nothing" is not an interface or a procedure with an explicit interface

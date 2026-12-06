program p
enumerator :: a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enumerator_outside.f90:2:1: error: an ENUMERATOR statement must be inside ENUM, BIND(C) ... END ENUM

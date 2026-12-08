program p
implicit type(t) (a)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_derived_type.f90:2:14: error: IMPLICIT TYPE is not supported; IMPLICIT takes INTEGER, REAL, DOUBLE PRECISION, COMPLEX, DOUBLE COMPLEX, LOGICAL or CHARACTER

! SFORT-OPTIONS: -ffixed-form
C     Arrays in an EQUIVALENCE group where none holds all the others.
      PROGRAM EQO
      REAL A(3), B(3)
      EQUIVALENCE (A(2), B(1))
      A = 1.
      PRINT *, B
      END
! EXPECT-EXIT: 1
! EXPECT-STDERR: equivalence_arrays_overlap.f90:5:26: error: EQUIVALENCE of arrays where none holds all the others is not supported yet

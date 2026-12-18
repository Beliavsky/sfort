! SFORT-OPTIONS: -ffixed-form --interfaces
C     --interfaces with an abstract interface: it goes in the module of
C     interfaces, the interface body of TOTAL imports it, and TOTAL itself,
C     still external, gets it with the module's USE.
      PROGRAM PEXT
      EXTERNAL SQ
      DOUBLE PRECISION SQ, TOTAL
      PRINT *, TOTAL(SQ, 3)
      END
      DOUBLE PRECISION FUNCTION SQ(X)
      DOUBLE PRECISION X
      SQ = X*X
      END
      DOUBLE PRECISION FUNCTION TOTAL(F, N)
      DOUBLE PRECISION F
      EXTERNAL F
      TOTAL = 0
      DO 10 I = 1, N
         TOTAL = TOTAL + F(DBLE(I))
   10 CONTINUE
      END
! EMIT-CONTAINS: import :: dp_fn_dp
! EMIT-CONTAINS: use backend_proc_ifaces_external_interfaces, only: dp_fn_dp
! EMIT-CONTAINS: procedure(dp_fn_dp) :: f

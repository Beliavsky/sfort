! SFORT-OPTIONS: -ffixed-form --interfaces --procedure-interfaces=none
C     --interfaces: the external procedures stay external, and a module of
C     interfaces for them (named after the file, with _interfaces) gives
C     their callers explicit interfaces. An interface body declares the
C     dummies as the procedure does, with the named constants their bounds
C     use; a dummy procedure only called (S of APPLY) or only given a type
C     (F of DIFF, as NSWC's DQXRRD has it) is declared EXTERNAL there.
C     SUMC has no interface: its dummy's bound is in COMMON.
      PROGRAM IFACE
      DOUBLE PRECISION SQ, DIFF
      EXTERNAL SQ, SHOW
      REAL A(4)
      COMMON /SIZE/ N
      N = 4
      A = 1.5
      PRINT *, DIFF(SQ, 3.0D0)
      CALL APPLY(SHOW, 2.5)
      CALL FILL(A)
      CALL SUMC(A)
      END
      DOUBLE PRECISION FUNCTION SQ(X)
      DOUBLE PRECISION X
      SQ = X*X
      END
      DOUBLE PRECISION FUNCTION DIFF(F, X)
      DOUBLE PRECISION F, X
      DIFF = (F(X + 1D-3) - F(X - 1D-3))/2D-3
      END
      SUBROUTINE APPLY(S, X)
      CALL S(X)
      END
      SUBROUTINE SHOW(X)
      PRINT '(F6.2)', X
      END
      SUBROUTINE FILL(A)
      PARAMETER (M = 4)
      REAL A(M)
      A(M) = 9
      END
      SUBROUTINE SUMC(A)
      COMMON /SIZE/ N
      REAL A(N)
      PRINT *, SUM(A)
      END
! EMIT-CONTAINS: module backend_interfaces_interfaces
! EMIT-CONTAINS: use backend_interfaces_interfaces, only: diff, sq, apply, show, fill
! EMIT-CONTAINS: external :: s
! EMIT-CONTAINS: external :: f
! EMIT-CONTAINS: integer, parameter :: m = 4
! EMIT-LACKS: real, external :: diff

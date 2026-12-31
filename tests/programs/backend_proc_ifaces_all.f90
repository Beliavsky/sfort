! SFORT-OPTIONS: -ffixed-form --keep-unused --procedure-interfaces=all
C     --procedure-interfaces=all: a dummy procedure no call of the file
C     reaches (of a library's entry point, here SOLVE and INTEG, which the
C     program does not call) also gets an interface, PURE, assumed from
C     how it is called: a function's arguments INTENT(IN); a subroutine's
C     IN where a call passes a constant or expression, OUT where it passes
C     a local variable first mentioned there (FV, IFLAG), else INOUT; an
C     array assumed-size.
      PROGRAM PALL
      PRINT *, 'ok'
      END
      SUBROUTINE SOLVE(FCN, N, X)
      INTEGER N, IFLAG
      DOUBLE PRECISION X(N), FV(10)
      CALL FCN(N, X, FV, IFLAG)
      X(1) = FV(1)
      END
      REAL FUNCTION INTEG(F, A, B)
      INTEG = (B - A)*(F(A) + F(B) + 4*F((A + B)/2))/6
      END
! EMIT-CONTAINS: pure subroutine sub_int_dpv_dpv_int(a1, a2, a3, a4)
! EMIT-CONTAINS: real(kind=dp), intent(out) :: a3(*)
! EMIT-CONTAINS: integer, intent(out) :: a4
! EMIT-CONTAINS: pure function real_fn_real(a1) result(r)
! EMIT-CONTAINS: procedure(sub_int_dpv_dpv_int) :: fcn
! EMIT-CONTAINS: pure function integ(f, a, b) result(integ_res)

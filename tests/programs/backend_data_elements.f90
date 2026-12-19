! SFORT-OPTIONS: -ffixed-form
C     An array that DATA sets give element by element, each element once,
C     with constant subscripts and literal values, gets the whole value:
C     a named constant where nothing may change it (IMACH, T; C, though
C     passed to SUMV, whose dummy is INTENT(IN)), else an initializer
C     (W, changed). One with an element left out (P) keeps its DATA.
      PROGRAM ELEMS
      DO 10 I = 1, 4
         PRINT *, IPM(I), TAB(I)
   10 CONTINUE
      PRINT *, CSUM(), WNEXT(), WNEXT(), PART()
      END
      INTEGER FUNCTION IPM(I)
      INTEGER IMACH(4)
      DATA IMACH(1) / 2 /
      DATA IMACH(3) / 7 /, IMACH(2) / 31 /
      DATA IMACH(4) / -5 /
      IPM = IMACH(I)
      END
      REAL FUNCTION TAB(I)
      REAL T(2,2)
      DATA T(1,1), T(2,1), T(1,2) / 1.0, 2.0, 3.0 /
      DATA T(2,2) / 4.0 /
      TAB = T(MOD(I-1,2)+1, (I+1)/2)
      END
      REAL FUNCTION CSUM()
      REAL C(3)
      DATA C(1), C(2), C(3) / 0.5, 1.5, 2.5 /
      CSUM = SUMV(C, 3)
      END
      REAL FUNCTION SUMV(V, N)
      REAL V(N)
      SUMV = 0
      DO 10 I = 1, N
         SUMV = SUMV + V(I)
   10 CONTINUE
      END
      REAL FUNCTION WNEXT()
      REAL W(2)
      DATA W(1) / 1.0 /, W(2) / 2.0 /
      W(1) = W(1) + W(2)
      WNEXT = W(1)
      END
      REAL FUNCTION PART()
      REAL P(3)
      DATA P(1), P(2) / 1.0, 2.0 /
      P(3) = 3.0
      PART = P(1) + P(2) + P(3)
      END
! EMIT-CONTAINS: integer, parameter :: imach(4) = [2, 31, 7, -5]
! EMIT-CONTAINS: real, parameter :: t(2, 2) = reshape([1.0, 2.0, 3.0, 4.0], [2, 2])
! EMIT-CONTAINS: real, parameter :: c(3) = [0.5, 1.5, 2.5]
! EMIT-CONTAINS: pure function csum() result(csum_res)
! EMIT-CONTAINS: real, save :: w(2) = [1.0, 2.0]
! EMIT-CONTAINS: data p(1), p(2) /1.0, 2.0/

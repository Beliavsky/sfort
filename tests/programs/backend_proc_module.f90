! SFORT-OPTIONS: -ffixed-form -std=legacy
C     The backend puts the external procedures in one module, named after
C     the file, so that every call has an explicit interface. Units outside
C     it USE the procedures they call; a declaration of one of them (REAL
C     H, EXTERNAL G) is left out. REAL GAMMA alone does not make GAMMA
C     external, so MAIN and H call the intrinsic, and H, in the module,
C     declares it INTRINSIC. D stays external: B passes it a procedure for
C     its variable dummy U, which an explicit interface rejects.
      PROGRAM MAIN
      EXTERNAL G
      REAL GAMMA, H
      CALL A(G, X)
      PRINT *, X, H(2.0), GAMMA(4.0)
      CALL B(X)
      END
C     G doubles
      FUNCTION G(X)
      G = 2*X
      END
      SUBROUTINE A(F, X)
      EXTERNAL F
      X = F(2.5)
      END
      FUNCTION H(Y)
      H = Y + GAMMA(3.0)
      END
      FUNCTION GAMMA(Z)
      GAMMA = Z*100
      END
      SUBROUTINE B(V)
      REAL W(3)
      EXTERNAL G
      W = 7
      CALL C(W, 3)
      CALL D(G, V)
      END
      SUBROUTINE D(U, V)
      V = V + 1
      PRINT *, V
      END
      SUBROUTINE C(V, N)
      REAL V(N)
      PRINT *, V
      END
! EMIT-CONTAINS: module backend_proc_module_procs
! EMIT-CONTAINS: use backend_proc_module_procs, only: a, g, h, b
! EMIT-CONTAINS: intrinsic :: gamma
! EMIT-CONTAINS: end module backend_proc_module_procs
! EMIT-LACKS: real :: gamma, h

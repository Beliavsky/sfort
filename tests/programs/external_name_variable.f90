! A variable named like an external function of the program, as FORTRAN 77
! programs have: a unit that assigns it, or passes it to a subroutine, has
! a variable; one that calls it has the function.
      program external_name_variable
      real beta, x, r
      external beta
      x = 2.0
      call twice(x, r)
      print *, r, beta(x)
      call user()
      end

      real function beta(y)
      real y
      beta = y**2
      end

      subroutine twice(y, beta)
      real y, beta
      beta = 2*y
      end

      subroutine user()
      real beta, gamma
      beta = 7.5
      call setit(gamma)
      print *, beta, gamma
      end

      subroutine setit(gamma)
      real gamma
      gamma = -1.0
      end

      real function gamma(y)
      real y
      gamma = y
      end
! SFORT-OPTIONS: --implicit-typing

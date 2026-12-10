! Passing a dummy procedure on through a dummy procedure with an implicit
! interface (EXTERNAL), as Numerical Recipes' odeint passes derivs to rkqs.
      program implicit_procedure_argument
      external derivs, step, half
      real y, f
      y = 1.0
      call drive(y, derivs, step)
      print *, y
      call apply(f, half)
      print *, f
      end

      subroutine drive(y, derivs, stepper)
      real y
      external derivs, stepper
      integer i
      do i = 1, 3
         call stepper(y, derivs)
      end do
      end

      subroutine step(y, derivs)
      real y, dy
      external derivs
      call derivs(y, dy)
      y = y + 0.5*dy
      end

      subroutine derivs(y, dy)
      real y, dy
      dy = -y
      end

      subroutine apply(f, func)
      real f, func
      external func
      call apply2(f, func)
      end

      subroutine apply2(f, func)
      real f, func
      external func
      f = func(3.0)
      end

      real function half(x)
      real x
      half = x/2
      end
! SFORT-OPTIONS: --implicit-typing

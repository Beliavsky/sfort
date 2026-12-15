! CLASS(*) pointers to TARGET CLASS(*) dummies whose actuals are INTEGER
! and REAL variables (fhash's pointer mode): they point to the variables
! themselves (views), so later changes show, a pointer taken from them by
! SELECT TYPE is associated with the variable, and SOURCE= copies.
module csm
  use iso_fortran_env, only: int32, real64
  implicit none
  type :: cont_t
    class(*), allocatable :: sd
    class(*), pointer :: sp => null()
  end type
contains
  function make(value, pointer) result(c)
    class(*), intent(in), target :: value
    logical, intent(in) :: pointer
    type(cont_t) :: c
    if (pointer) then
      c%sp => value
    else
      allocate (c%sd, source=value)
    end if
  end function
  subroutine get_i32(c, p)
    type(cont_t), intent(in) :: c
    integer(int32), pointer, intent(out) :: p
    p => null()
    select type (d => c%sp)
    type is (integer(int32))
      p => d
    end select
  end subroutine
  subroutine show(c)
    type(cont_t), intent(in) :: c
    if (associated(c%sp)) then
      select type (v => c%sp)
      type is (integer(int32))
        print *, 'int ptr', v
      type is (real(real64))
        print *, 'real ptr', v
      end select
    end if
    if (allocated(c%sd)) then
      select type (v => c%sd)
      type is (integer(int32))
        print *, 'int copy', v
      end select
    end if
  end subroutine
end module
program p
  use csm
  integer(int32), target :: n, m
  real(real64), target :: x
  integer(int32), pointer :: q
  type(cont_t) :: a, b, c, d
  n = 9
  x = 2.5d0
  m = 4
  a = make(n, .true.)
  b = make(x, .true.)
  c = make(m, .false.)
  n = 10
  x = -1.0d0
  m = 40
  call show(a)
  call show(b)
  call show(c)
  call get_i32(a, q)
  print *, associated(q), associated(q, n), q
  q = 77
  print *, n
  allocate (d%sd, source=a%sp)
  n = 1
  call show(d)
end program

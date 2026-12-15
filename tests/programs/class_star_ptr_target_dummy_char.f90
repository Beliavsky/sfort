! As class_star_ptr_target_dummy, for deferred-length and fixed-length
! CHARACTER variables.
module cs4m
  implicit none
  type :: cont_t
    class(*), pointer :: sp => null()
  end type
contains
  function make(value) result(c)
    class(*), intent(in), target :: value
    type(cont_t) :: c
    c%sp => value
  end function
  subroutine get_char(c, s)
    type(cont_t), intent(in) :: c
    character(:), pointer, intent(out) :: s
    s => null()
    select type (d => c%sp)
    type is (character(*))
      s => d
    end select
  end subroutine
  subroutine get_copy(c, s)
    type(cont_t), intent(in) :: c
    character(:), allocatable, intent(out) :: s
    select type (d => c%sp)
    type is (character(*))
      s = d
    end select
  end subroutine
end module
program p
  use cs4m
  character(:), allocatable, target :: a
  character(len=5), target :: f
  character(:), pointer :: q
  character(:), allocatable :: r
  type(cont_t) :: ca, cf
  a = 'A string to store'
  f = 'fixed'
  ca = make(a)
  cf = make(f)
  a(:) = 'An updated string'
  f = 'FIXED'
  call get_char(ca, q)
  print *, associated(q), associated(q, a), len(q), q
  call get_copy(ca, r)
  print *, len(r), r
  call get_char(cf, q)
  print *, associated(q, f), len(q), q
  q = 'abcde'
  print *, f
end program

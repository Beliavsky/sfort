! An absent OPTIONAL argument passed on to an OPTIONAL CLASS(*) dummy is
! absent there too (as M_io passes its absent SEP on to STR); a present one
! is passed as a CLASS(*) value; later copies for other calls are present.
program optional_to_class_star
  implicit none
  call outer('x')
  call outer('y', 'z')
  call outer_int()
  ! (Later copies of present values are not taken for absent ones.)
  call inner('direct', 'two')
  call inner(3)
contains
  subroutine outer(a, sep)
    character(*), intent(in) :: a
    character(*), intent(in), optional :: sep
    call inner(a, sep)
  end subroutine
  subroutine outer_int(n)
    integer, intent(in), optional :: n
    call inner('i', n)
  end subroutine
  subroutine inner(g0, g1)
    class(*), intent(in) :: g0
    class(*), intent(in), optional :: g1
    print *, present(g1)
    if (present(g1)) then
      select type (g1)
      type is (character(*)); print *, g1
      end select
    end if
  end subroutine
end program

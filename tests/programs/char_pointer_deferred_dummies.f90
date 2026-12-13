! Deferred-length CHARACTER POINTER dummies: associated in the callee (also
! with a TYPE IS associate of a CLASS(*) value), reallocated, OPTIONAL.
module m
  character(5), target :: x = 'first', y = 'other'
contains
  subroutine pick(c, which)
    character(:), pointer, intent(out) :: c
    integer, intent(in) :: which
    if (which == 1) then
      c => x
    else
      c => y
    end if
  end subroutine
  subroutine get_char(data, char, found)
    class(*), intent(in), target :: data
    character(:), pointer, intent(out), optional :: char
    logical, intent(out) :: found
    found = .false.
    select type (d => data)
    type is (character(*))
      if (present(char)) then
        char => d
        found = .true.
      end if
    end select
  end subroutine
  subroutine grow(c)
    character(:), pointer, intent(inout) :: c
    character(:), pointer :: old
    old => c
    allocate(character(len(old) + 1) :: c)
    c = old//'!'
  end subroutine
  logical function same(c, t)
    character(:), pointer, intent(in) :: c
    character(*), intent(in), target :: t
    same = associated(c, t)
  end function
end module
program p
  use m
  character(:), pointer :: q
  class(*), allocatable, target :: v
  logical :: ok
  call pick(q, 2)
  print *, q, associated(q, y), associated(q, x)
  call grow(q)
  print *, q, len(q), y
  v = 'held'
  call get_char(v, q, ok)
  print *, ok, q, len(q)
  call get_char(v, found=ok)
  print *, ok
end program

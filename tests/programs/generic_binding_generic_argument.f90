! The actual argument of a generic type-bound call is a reference to a
! generic type-bound function (as in fortranDF): it is resolved first, for
! its type to choose the binding.
module generic_binding_generic_argument_m
  implicit none
  type df
    logical :: a(4) = [.true., .true., .false., .false.]
    logical :: b(4) = [.true., .false., .true., .false.]
  contains
    procedure :: get_col, get_val
    generic :: getl => get_val, get_col
    procedure :: show, show_i
    generic :: put => show, show_i
  end type
contains
  pure function get_col(this, h, full) result(r)
    class(df), intent(in) :: this
    character(*), intent(in) :: h
    logical, intent(in), optional :: full
    logical, allocatable :: r(:)
    if (h == 'a') then
      r = this%a
    else
      r = this%b
    end if
  end function
  pure function get_val(this, h, i) result(r)
    class(df), intent(in) :: this
    character(*), intent(in) :: h
    integer, intent(in) :: i
    logical :: r
    r = this%a(i)
  end function
  subroutine show_i(this, x, label)
    class(df), intent(in) :: this
    integer, intent(in) :: x(:)
    character(*), intent(in) :: label
    print *, 'int ', label, x
  end subroutine
  subroutine show(this, x, label)
    class(df), intent(in) :: this
    logical, intent(in) :: x(:)
    character(*), intent(in) :: label
    print *, label, x
  end subroutine
end module
program generic_binding_generic_argument
  use generic_binding_generic_argument_m
  implicit none
  type(df) :: d
  print *, d%getl("a") .and. d%getl("b")
  call d%put(d%getl("a"), "a")
  call d%put(d%getl("a") .and. d%getl("b"), "a .and. b")
end program

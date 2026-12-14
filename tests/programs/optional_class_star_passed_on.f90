! An absent OPTIONAL ALLOCATABLE CLASS(*) dummy passed on to another such
! dummy (as yaftree's get_or_create_node does recursively) stays absent.
module optional_class_star_passed_on_m
implicit none
type :: nf_t
end type
contains
recursive subroutine walk(n, get_value, put_value)
  integer, intent(in) :: n
  class(*), intent(inout), allocatable, optional :: get_value
  class(*), intent(in), optional :: put_value
  print *, n, present(get_value), present(put_value)
  if (n == 0) then
    if (present(get_value)) get_value = nf_t()
    return
  end if
  call walk(n - 1, get_value=get_value, put_value=put_value)
end subroutine
end module
program optional_class_star_passed_on
use optional_class_star_passed_on_m
implicit none
class(*), allocatable :: v
call walk(2, put_value=5)
call walk(1, get_value=v)
select type (v)
type is (nf_t); print *, 'nf'
end select
end program optional_class_star_passed_on

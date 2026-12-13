! A type-bound function's result passed to a CLASS dummy, p(s%upper()) (as
! M_strings__oop's demo does); this crashed sfort.
module ms
  implicit none
  type string
    character(len=:), allocatable :: str
  contains
    procedure :: upper => s_upper
  end type
contains
  function s_upper(self) result(r)
    class(string), intent(in) :: self
    type(string) :: r
    r%str = self%str // '!'
  end function
  function p(self) result(out)
    class(string), intent(in) :: self
    character(len=len(self%str)) :: out
    out = self%str
  end function
end module
program binding_result_to_class
  use ms
  implicit none
  type(string) :: s
  s = string('ab')
  write (*, *) p(s%upper())
  write (*, *) p(s_upper(s))
end program

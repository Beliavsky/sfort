! A LOGICAL(1) literal passed to a LOGICAL(1) dummy, and mixed kinds: the
! backend keeps the literal's kind.
program logical_kind_literal_argument
implicit none
logical(1) :: b = .true.
logical(8) :: w
w = b
print *, w, kind(w .or. b), .not. w
call show(.true._1 .eqv. b)
contains
subroutine show(x)
   logical(1), intent(in) :: x
   print *, x
end subroutine show
end program logical_kind_literal_argument

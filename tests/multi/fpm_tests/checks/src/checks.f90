module checks
implicit none
contains
subroutine check(ok, what)
   logical, intent(in) :: ok
   character(*), intent(in) :: what
   if (.not. ok) then
      print *, "FAILED: ", what
      stop 1, quiet=.true.
   end if
   print *, "passed: ", what
end subroutine check
end module checks

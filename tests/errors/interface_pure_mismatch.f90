module m
  interface
    pure subroutine s(x)
      real, intent(out) :: x
    end subroutine s
  end interface
end module m
subroutine s(x)
  real, intent(out) :: x
  x = 1
end subroutine s
program p
  use m
  real :: y
  call s(y)
  print *, y
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: interface_pure_mismatch.f90:3:5: error: the interface of subroutine "s" says it is pure, but the subroutine is not

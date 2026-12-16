! The value of a reference to a function whose scalar POINTER result is
! disassociated: an error naming the function.
module m
contains
  function none() result(p)
    real, pointer :: p
    p => null()
  end function
end module
program p
  use m
  print *, none() + 1.
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: pointer_scalar_result_null.f90:12:12: error: pointer "none(...)" is not associated

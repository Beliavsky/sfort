module m
interface
  module subroutine s()
  end subroutine s
end interface
end module m
submodule (m) impl
contains
  module procedure s
  end procedure t
end submodule impl
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: end_procedure_mismatch.f90:10:17: error: END PROCEDURE name "t" does not match "s"

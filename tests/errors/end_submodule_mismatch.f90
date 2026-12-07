module m
end module m
submodule (m) impl
end submodule other
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: end_submodule_mismatch.f90:4:15: error: END SUBMODULE name "other" does not match "impl"

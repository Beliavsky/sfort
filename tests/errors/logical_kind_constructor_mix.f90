program p
logical(1) :: b = .true.
print *, [b, .false.]
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: logical_kind_constructor_mix.f90:3:14: error: the items of an array constructor must have the same type and kind, not LOGICAL(1) and LOGICAL(4); give a type, as in [real(8) :: ...]

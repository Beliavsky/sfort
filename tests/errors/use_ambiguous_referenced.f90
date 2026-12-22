! A name that two used modules give to different entities cannot be referenced.
module ma
    implicit none
    integer :: x = 1
end module ma
module mb
    implicit none
    real :: x = 2.0
end module mb
program p
    use ma
    use mb
    implicit none
    print *, x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: use_ambiguous_referenced.f90:14:5: error: "x" is ambiguous: modules it is used from have different entities of that name

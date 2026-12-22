! A FORALL assignment to an element of a derived-type array that reads
! other elements (through a component, which sfort holds as an array of
! its own) is not supported yet: an error, not the result of DO loops.
program p
    implicit none
    type t
        integer :: v
    end type t
    integer :: i
    type(t) :: a(3) = t(1)
    forall (i = 2:3) a(i) = t(a(i - 1)%v + 1)
    print *, a%v
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: forall_dependent_derived.f90:11:22: error: a FORALL assignment whose right side or mask reads elements of its target that other index values assign is only supported yet for an element or section of an array of intrinsic type, such as a(i) = a(i - 1)

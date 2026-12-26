! The expected output (forall_component_overlap.out) is not gfortran's:
! gfortran 17 and ifx 2025 assign the first FORALL's components in turn, as
! a DO loop would (see docs/compiler-bugs.md); a FORALL evaluates its value
! for every index value before it assigns any (F2018 10.2.4.2.3). The
! second FORALL assigns an ALLOCATABLE component of an ALLOCATABLE scalar
! (sfort reaches it through a window on the heap object), each section
! reading the one another index value assigns; gfortran is right there.
! BACKEND-SKIP: gfortran and ifx assign components of an array of structures in a FORALL one by one (docs/compiler-bugs.md)
module forall_component_overlap_m
    implicit none
    type box
        integer, allocatable :: a(:, :, :)
    end type
    type(box), allocatable :: z
end module forall_component_overlap_m

program forall_component_overlap
    use forall_component_overlap_m
    implicit none
    type t
        integer :: a(3)
    end type
    type(t) :: s(3)
    integer :: i, n2, n3
    do i = 1, 3
        s(i)%a = [i, 10*i, 100*i]
    end do
    forall (i = 2:3)
        s(i)%a = s(i - 1)%a + 1000
    end forall
    print '(9i6)', s(1)%a, s(2)%a, s(3)%a
    allocate (z)
    allocate (z%a(2, 2, 4))
    z%a = reshape([(n2, n2 = 1, 16)], [2, 2, 4])
    forall (n2 = 1:2, n3 = 1:3)
        z%a(n2, :, n3 + 1) = z%a(n2, :, n3) + 100
    end forall
    print '(16i4)', z%a
    forall (i = 1:2)
        z%a(i, 1, 1) = z%a(3 - i, 1, 1)
    end forall
    print '(16i4)', z%a
end program forall_component_overlap

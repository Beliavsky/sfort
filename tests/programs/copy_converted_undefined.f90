! An assignment that only copies a variable, or a section of an array,
! converted to another type or kind (or a CHARACTER variable, to another
! length) copies a value not yet defined without an error, as one of the
! same type does (tests/programs/copy_partly_defined.f90): the error comes
! only where the copy is used (tests/errors/copy_converted_used.f90).
program copy_converted_undefined
    implicit none
    real :: r, ra(4)
    double precision :: d, da(4), ds(3)
    integer :: i, ia(4)
    integer(8) :: i8
    complex :: z
    logical :: l
    logical(1) :: l1, la1(3)
    logical :: la(3)
    character(len=5) :: c5
    character(len=8) :: c8
    ! Not yet defined: copied, converted, and set afterwards.
    d = r
    i8 = i
    z = r
    l1 = l
    c8 = c5
    ra(1) = 1
    ra(3) = 3
    da = ra
    ds = ra(2:4)
    ia(2) = 7
    la(2) = .true.
    la1 = la
    ra = ia
    print *, da(1), da(3), ds(2), ra(2), la1(2)
    da(2) = 2
    da(4) = 4
    ds(1) = 0
    ra(1) = 0
    print *, da, ds(1:2)
    ! Defined: converted as usual.
    r = 2.5
    d = r
    i = 3
    i8 = i
    z = r
    l = .true.
    l1 = l
    c5 = 'abcde'
    c8 = c5
    print *, d, i8, z, l1, '[', c8, ']'
end program copy_converted_undefined

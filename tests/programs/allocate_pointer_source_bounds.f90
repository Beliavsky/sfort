! ALLOCATE of a POINTER array of intrinsic type with SOURCE= or MOLD= and no
! bounds (Fortran 2008): the bounds and values come from the source, a
! variable (its own bounds), a section or an array constructor (from 1).
program allocate_pointer_source_bounds
    implicit none
    character(:), pointer :: cp(:)
    character(3), pointer :: c3(:)
    integer, pointer :: ip(:), im(:, :)
    real, pointer :: rp(:)
    integer :: w(0:4) = [10, 11, 12, 13, 14], m(2:3, -1:1)
    character(3) :: s = "xyz"
    m = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    allocate (cp, source=["abc", s, "def"])
    print *, lbound(cp), ubound(cp), len(cp), cp
    allocate (c3, source=["123", "456"])
    print *, lbound(c3), ubound(c3), c3
    allocate (ip, source=w)
    print *, lbound(ip), ubound(ip), ip
    allocate (ip, source=w(1:3))
    print *, lbound(ip), ubound(ip), ip
    allocate (im, source=m)
    print *, lbound(im), ubound(im), im
    allocate (rp, mold=[1.0, 2.0, 3.0, 4.0])
    print *, lbound(rp), ubound(rp), size(rp)
    deallocate (cp, c3, ip, im, rp)
end program allocate_pointer_source_bounds

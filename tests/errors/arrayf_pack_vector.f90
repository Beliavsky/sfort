program p
    implicit none
    integer :: v(4)
    v = 1
    print *, pack(v, v > 0, [1, 2])
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: arrayf_pack_vector.f90:5:14: error: the VECTOR argument of PACK has 2 elements, fewer than the 4 selected

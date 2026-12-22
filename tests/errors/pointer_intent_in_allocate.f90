! INTENT(IN) of a POINTER dummy keeps its association: it may not be
! allocated (though the values of its target may be changed).
module m
contains
    subroutine s(p)
        integer, pointer, intent(in) :: p(:)
        p = 0
        allocate (p(3))
    end subroutine s
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pointer_intent_in_allocate.f90:8:19: error: cannot change the association of INTENT(IN) pointer "p"

program p
    call s('abc')
contains
    subroutine s(c)
        character(len=*), value :: c
        print *, c
    end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: value_len_star.f90:5:36: error: CHARACTER VALUE argument "c" must have a constant length

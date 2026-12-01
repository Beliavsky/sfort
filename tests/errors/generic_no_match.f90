module m
    interface f
        module procedure fi
    end interface
contains
    integer function fi(k)
        integer, intent(in) :: k
        fi = k
    end function fi
end module m
program p
    use m
    implicit none
    print *, f(1.5)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: generic_no_match.f90:14:14: error: no specific procedure of generic "f" matches these arguments

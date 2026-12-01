module m
contains
    pure integer function f(k)
        integer, intent(in) :: k
        f = g(k)
    contains
        integer function g(j)
            integer, intent(in) :: j
            g = j
        end function g
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: internal_impure_in_pure.f90:7:9: error: internal procedure "g" of pure function "f" must be PURE

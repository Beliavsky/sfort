module m
contains
    recursive integer function f(n) result(r)
        integer, intent(in) :: n
        r = f(n + 1)
    end function f
end module m
program p
    use m
    print *, f(1)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: recursive_endless.f90:5:13: error: procedure calls are nested more than a million deep (endless recursion?)

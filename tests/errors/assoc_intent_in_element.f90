module m
contains
    subroutine s(a)
        integer, intent(in) :: a(:)
        associate (x => a(1))
            x = 2
        end associate
    end subroutine s
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: assoc_intent_in_element.f90:6:13: error: cannot change associate name "x": its selector is an expression or cannot be changed

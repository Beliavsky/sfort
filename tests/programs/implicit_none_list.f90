subroutine hello(n)
    implicit none (type, external)
    integer, intent(in) :: n
    print *, 'hello', n
end subroutine hello
integer function twice(n)
    implicit none ()
    integer, intent(in) :: n
    twice = 2 * n
end function twice
module m
    implicit none (external, type)
contains
    integer function thrice(n)
        integer, intent(in) :: n
        thrice = 3 * n
    end function thrice
    subroutine run()
        integer, external :: twice
        interface
            subroutine hello(n)
                integer, intent(in) :: n
            end subroutine hello
        end interface
        call hello(twice(thrice(1)))
    end subroutine run
end module m
program p
    use m
    implicit none (type, external)
    external :: hello
    call run()
    call hello(7)
    call inner()
contains
    subroutine inner()
        print *, 'inner'
    end subroutine inner
end program p

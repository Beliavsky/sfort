! A function result whose type the FUNCTION statement gives and whose shape a
! DIMENSION statement gives (Fujitsu suite 0071_0038).
module result_dimension_statement_m
    implicit none
contains
    real function f() result(zz)
        dimension zz(3)
        zz = [1.0, 2.0, 3.0]
    end function f
    integer(8) function g(n)
        integer, intent(in) :: n
        dimension g(n)
        g = 7
    end function g
end module result_dimension_statement_m

program result_dimension_statement
    use result_dimension_statement_m
    implicit none
    print *, f(), size(f())
    print *, g(2), kind(g(1))
end program result_dimension_statement

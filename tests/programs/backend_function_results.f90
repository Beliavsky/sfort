! A function without RESULT written with RESULT(name_res): its name as
! the result renamed throughout (also in an internal procedure, which has
! it by host association), the type of its prefix declared after the
! dummies and before the locals, on a line of its own. A function with
! RESULT keeps its name.
module backend_function_results_m
  implicit none
contains
  double precision function avg(x, n)
    integer, intent(in) :: n
    double precision, intent(in) :: x(n)
    integer :: i
    avg = 0
    do i = 1, n
      avg = avg + x(i)
    end do
    avg = avg/n
  end function avg
  function twice(x)
    real, intent(in) :: x(:)
    real :: twice(size(x)), w
    w = 2
    twice = w*x
    twice(1) = twice(1) + 1
  end function twice
  character(len=5) function tag(k)
    integer, intent(in) :: k
    write (tag, '(a,i3)') 'k=', k
  end function tag
  function g(y) result(r)
    real, intent(in) :: y
    real :: r
    r = y + inner()
  contains
    real function inner()
      inner = y*2
    end function inner
  end function g
  integer function count3()
    count3 = 3
    call bump()
  contains
    subroutine bump()
      count3 = count3 + 1
    end subroutine bump
  end function count3
end module backend_function_results_m
program backend_function_results
  use backend_function_results_m
  implicit none
  double precision :: x(3) = [1d0, 2d0, 3d0]
  print *, avg(x, 3), twice([1.0, 2.0]), tag(7), g(1.5), count3()
end program backend_function_results
! EMIT-CONTAINS: function avg(x, n) result(avg_res)
! EMIT-CONTAINS: avg_res = avg_res/n
! EMIT-CONTAINS: real :: twice_res(size(x))
! EMIT-CONTAINS: twice_res(1) = twice_res(1) + 1
! EMIT-CONTAINS: write (tag_res, '(a, i3)') 'k=', k
! EMIT-CONTAINS: function g(y) result(r)
! EMIT-CONTAINS: count3_res = count3_res + 1
! EMIT-LACKS: double precision function

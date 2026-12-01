module grading
    implicit none
contains
    pure function grade(score) result(g)
        integer, intent(in) :: score
        character(len=1) :: g
        select case (score)
        case (90:)
            g = 'A'
        case (80:89)
            g = 'B'
        case (70:79)
            g = 'C'
        case (:69)
            g = 'F'
        end select
    end function grade

    pure integer function days_in(month, leap)
        character(len=*), intent(in) :: month
        logical, intent(in) :: leap
        select case (month)
        case ('feb')
            days_in = 28
            if (leap) days_in = 29
        case ('apr', 'jun', 'sep', 'nov')
            days_in = 30
        case default
            days_in = 31
        end select
    end function days_in
end module grading

program select_demo
    use grading
    implicit none
    integer :: i, n
    integer(8) :: big
    character(len=8) :: word
    logical :: flag
    do i = 1, 12
        select case (i)
        case (1, 3, 5, 7, 9, 11)
            print *, i, 'odd'
        case (2, 4, 6)
            print *, i, 'small even'
        case default
            print *, i, 'other'
        end select
    end do
    print *, grade(95), grade(85), grade(72), grade(10), grade(100)
    print *, days_in('feb', .false.), days_in('feb', .true.), days_in('jun', .false.), days_in('jan', .false.)
    flag = .true.
    select case (flag)
    case (.true.)
        print *, 'true branch'
    case (.false.)
        print *, 'false branch'
    end select
    word = 'banana'
    select case (word)
    case ('a':'azzzzzzz')
        print *, 'starts with a'
    case ('b':'bzzzzzzz')
        print *, 'starts with b'
    case default
        print *, 'something else'
    end select
    select case (trim(word) // 's')
    case ('bananas')
        print *, 'plural matched'
    end select
    n = 0
    outer: do i = 1, 10
        select case (mod(i, 4))
        case (0)
            cycle outer
        case (3)
            n = n + 100
            if (i > 6) exit outer
        case default
            n = n + i
        end select
    end do outer
    print *, n, i
    big = 5000000000_8
    pick: select case (big)
    case (:4999999999_8)
        print *, 'below'
    case (5000000000_8:) pick
        print *, 'at or above'
    end select pick
    select case (n)
    case (1000:)
        print *, 'not reached'
    end select
    print *, 'done'
end program select_demo

module text
    implicit none
contains
    pure function upper(s) result(u)
        character(len=*), intent(in) :: s
        character(len=len(s)) :: u
        integer :: i, c
        u = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= iachar('a') .and. c <= iachar('z')) u(i:i) = achar(c - 32)
        end do
    end function upper

    pure function reverse(s) result(r)
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: r
        integer :: i
        r = ''
        do i = len(s), 1, -1
            r = r // s(i:i)
        end do
    end function reverse

    pure integer function count_char(s, c)
        character(len=*), intent(in) :: s
        character, intent(in) :: c
        integer :: i
        count_char = 0
        do i = 1, len(s)
            if (s(i:i) == c) count_char = count_char + 1
        end do
    end function count_char

    pure function join(words, sep) result(r)
        character(len=*), intent(in) :: words(:), sep
        character(len=:), allocatable :: r
        integer :: i
        r = trim(words(1))
        do i = 2, size(words)
            r = r // sep // trim(words(i))
        end do
    end function join

    subroutine sort_words(w)
        character(len=*), intent(inout) :: w(:)
        character(len=len(w)) :: t
        integer :: i, j
        do i = 2, size(w)
            t = w(i)
            j = i - 1
            do while (j >= 1)
                if (w(j) <= t) exit
                w(j + 1) = w(j)
                j = j - 1
            end do
            w(j + 1) = t
        end do
    end subroutine sort_words

    subroutine split_first(s, first, rest)
        character(len=*), intent(in) :: s
        character(len=*), intent(out) :: first, rest
        integer :: k
        k = index(s, ' ')
        if (k == 0) then
            first = s
            rest = ''
        else
            first = s(:k - 1)
            rest = adjustl(s(k + 1:))
        end if
    end subroutine split_first

    pure function itoa(n) result(s)
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        character(len=20) :: buf
        write (buf, '(i0)') n
        s = trim(buf)
    end function itoa
end module text

program char_arrays
    use text
    implicit none
    character(len=6) :: names(4), first, rest
    character(len=3), parameter :: codes(*) = ['abc', 'def', 'ghi']
    character(len=8) :: tags(3) = ['x       ', 'yy      ', 'zzz     ']
    character(len=:), allocatable :: line
    integer :: i
    names = ['delta ', 'alpha ', 'charli', 'bravo ']
    print *, names
    print *, names(2), '|', names(2)(1:3), '|', len(names), size(names)
    print *, codes, len(codes), size(codes)
    print *, tags
    print *, len_trim(names), index(names, 'a'), names == 'alpha'
    print *, upper('hello, world'), '|', reverse('stressed'), '|', count_char('banana', 'a')
    call sort_words(names)
    print *, names
    print *, join(names, ', ')
    print *, '[', join(codes, '-'), ']'
    call split_first('hello big world', first, rest)
    print *, '[', first, '][', rest, ']'
    line = itoa(2024) // '-' // itoa(-7)
    print *, line, len(line)
    names(1)(1:1) = 'Z'
    print *, names(1)
    print '(4(a, :, "/"))', names
    print '(a6, i3)', (names(i), len_trim(names(i)), i = 1, 2)
    print *, [character(len=4) :: 'a', 'bb', 'ccccc']
    print *, adjustr(names), iachar(names(2)(1:1))
    print *, any(names == 'bravo'), count(len_trim(names) > 5), maxloc(len_trim(names))
    tags(2) = upper(tags(2))
    print *, tags
end program char_arrays

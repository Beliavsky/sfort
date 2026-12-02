! Construct names on IF and SELECT CASE, and EXIT from IF, SELECT CASE,
! SELECT TYPE, BLOCK and ASSOCIATE constructs (Fortran 2008).
module things
    implicit none
    type :: thing
        integer :: v = 1
    end type thing
end module things

program named_constructs
    use things
    implicit none
    integer :: i, k
    class(thing), allocatable :: t
    do i = 1, 4
        check: if (i > 1) then
            if (i == 3) exit check
            print *, 'checked', i
        else if (i == 0) then check
            print *, 'never'
        else check
            print *, 'first', i
        end if check
    end do
    k = 2
    pick: select case (k)
    case (1) pick
        print *, 'one'
    case (2) pick
        if (k > 1) exit pick
        print *, 'not here'
    case default pick
        print *, 'other'
    end select pick
    print *, 'after select'
    allocate (t)
    which: select type (t)
    type is (thing)
        if (t%v == 1) exit which
        print *, 'not here either'
    end select which
    outer: do i = 1, 3
        inner: if (i >= 2) then
            if (i == 2) cycle outer
            exit outer
        end if inner
        print *, 'loop', i
    end do outer
    print *, 'i =', i
    named: block
        integer :: j
        do j = 1, 10
            if (j == 3) exit named
        end do
        print *, 'not reached'
    end block named
    print *, 'done'
end program named_constructs

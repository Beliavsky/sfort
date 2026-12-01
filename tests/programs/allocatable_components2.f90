module people
    implicit none
    type :: person
        character(len=:), allocatable :: name
        integer :: age = 0
    end type person
    type :: buffer
        integer, allocatable :: data(:)
    end type buffer
    type :: team
        character(len=20) :: title = 'none'
        type(buffer) :: scores
        type(person) :: lead
    end type team
contains
    subroutine push(b, v)
        type(buffer), intent(inout) :: b
        integer, intent(in) :: v
        if (allocated(b%data)) then
            b%data = [b%data, v]
        else
            b%data = [v]
        end if
    end subroutine push

    function longest(ps) result(name)
        type(person), intent(in) :: ps(:)
        character(len=:), allocatable :: name
        integer :: i
        name = ''
        do i = 1, size(ps)
            if (len(ps(i)%name) > len(name)) name = ps(i)%name
        end do
    end function longest
end module people

program nested_alloc
    use people
    implicit none
    type(person) :: crew(3)
    type(team) :: t, t2
    integer :: i
    crew(1) = person('Ada', 36)
    crew(2) = person('Grace Hopper', 85)
    crew(3)%name = 'Linus'
    crew(3)%age = 54
    do i = 1, 3
        print '(a, ":", i0, " (", i0, ")")', crew(i)%name, crew(i)%age, len(crew(i)%name)
    end do
    print *, longest(crew)
    t%title = 'compilers'
    t%lead = crew(2)
    do i = 1, 4
        call push(t%scores, i * i)
    end do
    print *, trim(t%title), ' ', t%lead%name, t%scores%data
    t2 = t
    call push(t2%scores, 99)
    print *, size(t%scores%data), size(t2%scores%data), t2%scores%data(5)
    deallocate (t%scores%data)
    print *, allocated(t%scores%data), allocated(t2%scores%data)
    deallocate (t%lead%name)
    print *, allocated(t%lead%name), t2%lead%name
end program nested_alloc

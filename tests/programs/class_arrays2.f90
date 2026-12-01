module zoo
    implicit none
    type :: animal
        integer :: legs = 4
    contains
        procedure :: count_legs
    end type animal
    type, extends(animal) :: bird
    contains
        procedure :: count_legs => bird_legs
    end type bird
    class(animal), allocatable :: herd(:)
contains
    integer function count_legs(self, others)
        class(animal), intent(in) :: self
        class(animal), intent(in) :: others(:)
        integer :: i
        count_legs = self%legs
        do i = 1, size(others)
            count_legs = count_legs + others(i)%legs
        end do
    end function count_legs
    integer function bird_legs(self, others)
        class(bird), intent(in) :: self
        class(animal), intent(in) :: others(:)
        bird_legs = 2 + 100 * size(others)
    end function bird_legs
    subroutine make(list, n)
        class(animal), allocatable, intent(inout) :: list(:)
        integer, intent(in) :: n
        if (allocated(list)) deallocate (list)
        allocate (bird :: list(n))
        list(1)%legs = 2
    end subroutine make
end module zoo

program g
    use zoo
    implicit none
    class(animal), allocatable :: one, flock(:)
    allocate (herd(3))
    herd(2)%legs = 3
    allocate (one, source=animal(1))
    print *, one%count_legs(herd)
    deallocate (one)
    allocate (bird :: one)
    print *, one%count_legs(herd)
    call make(flock, 4)
    print *, size(flock), flock(1)%legs, flock(2)%count_legs(herd), herd(1)%count_legs(flock)
    call make(flock, 2)
    print *, size(flock)
end program g

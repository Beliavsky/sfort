module shapes
    implicit none
    private
    public :: circle, stack, counter_t

    type :: circle
        real :: r = 1.0
        character(len=8) :: label = 'circle'
    contains
        procedure :: area => circle_area
        procedure :: scale
        procedure :: describe
        procedure, nopass :: unit_area
        procedure, pass(c) :: ratio
    end type circle

    type :: stack
        integer, allocatable :: items(:)
        integer :: top = 0
    contains
        procedure :: push
        procedure :: pop
        procedure :: size => stack_size
        procedure :: is_empty
    end type stack

    type :: counter_t
        integer :: count = 0
    contains
        procedure :: tick
        procedure :: get
    end type counter_t
contains
    pure real function circle_area(self)
        class(circle), intent(in) :: self
        circle_area = 3.14159 * self%r**2
    end function circle_area

    subroutine scale(self, f)
        class(circle), intent(inout) :: self
        real, intent(in) :: f
        self%r = self%r * f
    end subroutine scale

    function describe(self) result(s)
        class(circle), intent(in) :: self
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(f8.3)') self%area()
        s = trim(self%label) // ' of area ' // trim(adjustl(buf))
    end function describe

    real function unit_area()
        unit_area = 3.14159
    end function unit_area

    real function ratio(x, c)
        real, intent(in) :: x
        class(circle), intent(in) :: c
        ratio = c%area() / x
    end function ratio

    subroutine push(self, v)
        class(stack), intent(inout) :: self
        integer, intent(in) :: v
        integer, allocatable :: tmp(:)
        if (.not. allocated(self%items)) allocate (self%items(2))
        if (self%top == size(self%items)) then
            allocate (tmp(2 * size(self%items)))
            tmp(1:self%top) = self%items(1:self%top)
            call move_alloc(tmp, self%items)
        end if
        self%top = self%top + 1
        self%items(self%top) = v
    end subroutine push

    subroutine pop(self, v)
        class(stack), intent(inout) :: self
        integer, intent(out) :: v
        v = self%items(self%top)
        self%top = self%top - 1
    end subroutine pop

    integer function stack_size(self)
        class(stack), intent(in) :: self
        stack_size = self%top
    end function stack_size

    logical function is_empty(self)
        class(stack), intent(in) :: self
        is_empty = self%top == 0
    end function is_empty

    subroutine tick(self, n)
        class(counter_t), intent(inout) :: self
        integer, intent(in), optional :: n
        if (present(n)) then
            self%count = self%count + n
        else
            self%count = self%count + 1
        end if
    end subroutine tick

    integer function get(self)
        class(counter_t), intent(in) :: self
        get = self%count
    end function get
end module shapes

program type_bound
    use shapes
    implicit none
    type(circle) :: c
    type(stack) :: s
    type(counter_t) :: k
    integer :: v, i
    print *, c%area(), c%unit_area()
    call c%scale(2.0)
    print *, c%r, c%area(), c%ratio(2.0)
    print '(a)', c%describe()
    do i = 1, 5
        call s%push(i * 10)
    end do
    print *, s%size(), size(s%items), s%is_empty()
    do while (.not. s%is_empty())
        call s%pop(v)
        write (*, '(i0, 1x)', advance='no') v
    end do
    print *
    call k%tick()
    call k%tick(5)
    call k%tick(n=2)
    print *, k%get(), k%get() * 2 + c%area()
end program type_bound

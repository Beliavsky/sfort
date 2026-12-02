! The expected output is in tbp_generic_copies.out (from gfortran 17): gfortran 14 does not copy recursive allocatable components deeply.
module vec_mod
    implicit none
    type :: vec
        real :: x = 0, y = 0
    contains
        procedure :: add_vec, add_real, scale_by, dot
        generic :: operator(+) => add_vec, add_real
        generic :: operator(*) => scale_by
        generic :: operator(.dot.) => dot
        procedure :: assign_real
        generic :: assignment(=) => assign_real
        procedure :: norm_1, norm_p
        generic :: norm => norm_1, norm_p
    end type vec
contains
    type(vec) function add_vec(a, b)
        class(vec), intent(in) :: a, b
        add_vec = vec(a%x + b%x, a%y + b%y)
    end function add_vec
    type(vec) function add_real(a, r)
        class(vec), intent(in) :: a
        real, intent(in) :: r
        add_real = vec(a%x + r, a%y + r)
    end function add_real
    type(vec) function scale_by(a, f)
        class(vec), intent(in) :: a
        real, intent(in) :: f
        scale_by = vec(a%x * f, a%y * f)
    end function scale_by
    real function dot(a, b)
        class(vec), intent(in) :: a, b
        dot = a%x * b%x + a%y * b%y
    end function dot
    subroutine assign_real(a, r)
        class(vec), intent(inout) :: a
        real, intent(in) :: r
        a%x = r
        a%y = r
    end subroutine assign_real
    real function norm_1(a)
        class(vec), intent(in) :: a
        norm_1 = abs(a%x) + abs(a%y)
    end function norm_1
    real function norm_p(a, p)
        class(vec), intent(in) :: a
        integer, intent(in) :: p
        norm_p = (abs(a%x)**p + abs(a%y)**p)**(1.0 / p)
    end function norm_p
end module vec_mod

module zoo_mod
    implicit none
    type :: animal
        character(len=8) :: name = ''
    contains
        procedure :: noise
    end type animal
    type, extends(animal) :: dog
        integer :: tricks = 0
    contains
        procedure :: noise => dog_noise
    end type dog
    type :: cage
        integer :: id = 0
        class(animal), allocatable :: pet
    end type cage
    type :: tree
        integer :: v = 0
        type(tree), allocatable :: left, right
    end type tree
contains
    function noise(a) result(s)
        class(animal), intent(in) :: a
        character(len=8) :: s
        s = '...'
    end function noise
    function dog_noise(a) result(s)
        class(dog), intent(in) :: a
        character(len=8) :: s
        s = 'woof'
    end function dog_noise
    recursive subroutine insert(t, v)
        type(tree), intent(inout) :: t
        integer, intent(in) :: v
        if (v < t%v) then
            if (.not. allocated(t%left)) then
                allocate (t%left)
                t%left%v = v
            else
                call insert(t%left, v)
            end if
        else
            if (.not. allocated(t%right)) then
                allocate (t%right)
                t%right%v = v
            else
                call insert(t%right, v)
            end if
        end if
    end subroutine insert
    recursive integer function total(t) result(s)
        type(tree), intent(in) :: t
        s = t%v
        if (allocated(t%left)) s = s + total(t%left)
        if (allocated(t%right)) s = s + total(t%right)
    end function total
end module zoo_mod

program more_poly
    use vec_mod
    use zoo_mod
    implicit none
    type(vec) :: a, b, c
    type(cage) :: cages(3), copy
    class(animal), allocatable :: x, y
    type(tree) :: root, root2
    integer :: i
    a = vec(1.0, 2.0)
    b = vec(3.0, -1.0)
    c = a + b
    print *, c, a + 10.0, a * 2.0, a .dot. b
    c = 5.0
    print *, c, a%norm(), b%norm(2)
    cages(1) = cage(1, dog('rex', 3))
    cages(2)%id = 2
    allocate (cages(2)%pet, source=animal('blob'))
    cages(3)%id = 3
    do i = 1, 3
        if (allocated(cages(i)%pet)) then
            print *, cages(i)%id, cages(i)%pet%name, cages(i)%pet%noise()
        else
            print *, cages(i)%id, 'empty'
        end if
    end do
    copy = cages(1)
    copy%pet%name = 'copy'
    print *, cages(1)%pet%name, copy%pet%name, copy%pet%noise()
    allocate (x, source=dog('fido', 1))
    y = x
    y%name = 'clone'
    print *, x%name, y%name, y%noise()
    select type (y)
    type is (dog)
        print *, 'y is a dog with tricks', y%tricks
    end select
    root%v = 50
    do i = 1, 7
        call insert(root, mod(i * 37, 100))
    end do
    print *, total(root), root%left%v, root%right%v
    root2 = root
    root2%left%v = -1
    print *, root%left%v, root2%left%v, total(root2)
end program more_poly

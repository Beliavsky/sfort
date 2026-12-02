module a
    implicit none
    private
    public :: da, operator(==)
    type :: da
        integer :: v
    end type da
    interface operator(==)
        module procedure da_eq
    end interface
contains
    elemental logical function da_eq(x, y)
        type(da), intent(in) :: x, y
        da_eq = x%v == y%v
    end function da_eq
end module a

module b
    use a, only: da, operator(==)
    implicit none
    private
    public :: db, da, operator(==)
    type :: db
        type(da) :: d
        integer :: w
    end type db
    interface operator(==)
        module procedure db_eq
    end interface
contains
    elemental logical function db_eq(x, y)
        type(db), intent(in) :: x, y
        db_eq = x%d == y%d .and. x%w == y%w
    end function db_eq
end module b

program t21
    use b
    implicit none
    type(db) :: p, q
    p = db(da(1), 2)
    q = db(da(1), 3)
    print *, p == q, p == p, p%d == q%d, da(4) == da(5)
end program t21

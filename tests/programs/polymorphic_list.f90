module items
    implicit none
    type :: item
        class(item), pointer :: next => null()
    contains
        procedure :: show => show_item
        procedure :: weight
    end type item
    type, extends(item) :: book
        character(len=12) :: title = ''
        integer :: pages = 0
    contains
        procedure :: show => show_book
        procedure :: weight => book_weight
    end type book
    type, extends(item) :: disk
        real :: gb = 0
    contains
        procedure :: show => show_disk
    end type disk
contains
    subroutine show_item(x)
        class(item), intent(in) :: x
        print *, 'an item'
    end subroutine show_item
    subroutine show_book(x)
        class(book), intent(in) :: x
        print '(a, a, a, i0, a)', 'book "', trim(x%title), '" (', x%pages, ' pages)'
    end subroutine show_book
    subroutine show_disk(x)
        class(disk), intent(in) :: x
        print '(a, f6.1, a)', 'disk of ', x%gb, ' GB'
    end subroutine show_disk
    real function weight(x)
        class(item), intent(in) :: x
        weight = 1
    end function weight
    real function book_weight(x)
        class(book), intent(in) :: x
        book_weight = 0.01 * x%pages
    end function book_weight
end module items

program shelf
    use items
    implicit none
    class(item), pointer :: head => null(), p, q
    real :: total
    allocate (book :: p)
    select type (p)
    type is (book)
        p%title = 'Fortran 2018'
        p%pages = 400
    end select
    p%next => head
    head => p
    allocate (p, source=disk(gb=4.7))
    p%next => head
    head => p
    allocate (item :: p)
    p%next => head
    head => p
    allocate (p, source=book(title='Numerics', pages=250))
    p%next => head
    head => p
    total = 0
    q => head
    do while (associated(q))
        call q%show()
        total = total + q%weight()
        q => q%next
    end do
    print *, 'total weight', total
end program shelf

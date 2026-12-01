module animals
    implicit none
    type, abstract :: animal
        character(len=10) :: name = ''
    contains
        procedure(speak_iface), deferred :: speak
        procedure :: intro
    end type animal
    abstract interface
        function speak_iface(a) result(s)
            import :: animal
            class(animal), intent(in) :: a
            character(len=20) :: s
        end function speak_iface
    end interface
    type, extends(animal) :: dog
        integer :: tricks = 0
    contains
        procedure :: speak => dog_speak
    end type dog
    type, extends(animal) :: cat
        logical :: indoor = .true.
    contains
        procedure :: speak => cat_speak
    end type cat
    type, extends(dog) :: puppy
    contains
        procedure :: speak => puppy_speak
    end type puppy
contains
    function dog_speak(a) result(s)
        class(dog), intent(in) :: a
        character(len=20) :: s
        s = 'woof'
    end function dog_speak
    function cat_speak(a) result(s)
        class(cat), intent(in) :: a
        character(len=20) :: s
        s = 'meow'
    end function cat_speak
    function puppy_speak(a) result(s)
        class(puppy), intent(in) :: a
        character(len=20) :: s
        s = 'yip'
    end function puppy_speak
    subroutine intro(a)
        class(animal), intent(in) :: a
        print '(a, " says ", a)', trim(a%name), trim(a%speak())
    end subroutine intro

    subroutine inspect(a)
        class(animal), intent(in) :: a
        select type (a)
        type is (dog)
            print *, trim(a%name), ' is a dog with tricks:', a%tricks
        type is (cat)
            print *, trim(a%name), ' is a cat, indoor:', a%indoor
        class is (dog)
            print *, trim(a%name), ' is some kind of dog, tricks:', a%tricks
        class default
            print *, 'unknown animal'
        end select
    end subroutine inspect
end module animals

program zoo
    use animals
    implicit none
    class(animal), allocatable :: pet
    type(dog) :: rex
    type(cat) :: tom
    print *, allocated(pet)
    allocate (dog :: pet)
    pet%name = 'buddy'
    call pet%intro()
    call inspect(pet)
    select type (p => pet)
    type is (dog)
        p%tricks = 3
    end select
    call inspect(pet)
    deallocate (pet)
    print *, allocated(pet)
    allocate (pet, source=cat('felix', .false.))
    call pet%intro()
    call inspect(pet)
    pet = puppy('bit', 1)
    call pet%intro()
    call inspect(pet)
    rex = dog('rex', 5)
    tom = cat('tom', .true.)
    call rex%intro()
    call tom%intro()
    call inspect(rex)
    call inspect(tom)
end program zoo

! The Fortran 2028 preprocessor's macros (J3 papers 25-142r2 and 25-176r3,
! with -std=f2028): gfortran's preprocessor is cpp in traditional mode, with
! none of # in Fortran's way, ## with placemarkers, variadic macros,
! __VA_OPT__, rescanning with hide sets or macro calls continued with "&",
! so the output is in the .out file, as the papers' and C 2023's examples
! give it.
#define fox rabbit
#define STR(...) #__VA_ARGS__
#define XSTR(...) STR(__VA_ARGS__)
#define CAT(a, b) a ## b
#define LOG(msg, ...) call log_message(msg __VA_OPT__(, __VA_ARGS__))
#define ASSIGN(x, y) x = y
#define ADD(a,b) a+b
#define SQ(x) ((x)*(x))
#define EMPTY
#define LINE_STR STR(__LINE__)
#define x 3
#define f(a) f(x * (a))
#undef x
#define x 2
#define g f
#define z z[0]
#define t(a) a
#define p() int
#define q(x) x
#define r(x,y) x ## y
#define F(...) ff(0 __VA_OPT__(,) __VA_ARGS__)
#define G(X, ...) ff(0, X __VA_OPT__(,) __VA_ARGS__)
#define SDEF(sname, ...) S sname __VA_OPT__(= { __VA_ARGS__ })
#define EMP
#define A 1
#define A   1
program fpp_macros
    implicit none
    integer :: arr(10,10), xy, n, b(20,20)
    character(len=40) :: s
    xy = 0; arr = 0; b = 0
    s = STR( The "quick"   brown fox )
    print '(a)', trim(s)
    CAT(x, y) = 5
    print *, xy
    LOG("hello")
    LOG("pair", 1, 2)
    ASSIGN(arr(5,6), b(1,2) + 7)
    print *, arr(5,6)
    n = ADD(1, & ! first argument is 1
            2)   ! second argument is 2
    print *, n, SQ(n+1)
    print *, __STDF__, __LINE__, EMPTY A
    print '(a)', LINE_STR
    print *, CAT(1,2) + CAT(,3) + CAT(4,)
    print '(a)', XSTR(f(y+1) + f(f(z)) % t(t(g)(0) + t)(1);)
    print '(a)', XSTR(p() i[q()] = { q(1), r(2,3), r(4,), r(,5), r(,) };)
    print '(a)', XSTR(F(a,b,c) F() F(EMP) G(a,b,c) G(a,) G(a))
    print '(a)', XSTR(SDEF(foo); SDEF(bar, 1, 2);)
    print '(a)', XSTR(ASSIGN(arr(5,6)[7,8], foo{T1, T2}(9, b[10,11])))
contains
    subroutine log_message(msg, i, j)
        character(*), intent(in) :: msg
        integer, intent(in), optional :: i, j
        if (present(i)) then
            print *, msg, i, j
        else
            print *, msg
        end if
    end subroutine log_message
end program fpp_macros
! SFORT-OPTIONS: -std=f2028

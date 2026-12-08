! A test that passes.
program test_add
use adder
use checks
call check(add(2, 2) == 4, "2 + 2")
end program test_add

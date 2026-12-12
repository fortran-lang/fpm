program preprocess_fypp_stdlib
    use stdlib_sorting, only: sort
    implicit none

    integer :: values(3) = [3, 1, 2]

    call sort(values)
    if (any(values /= [1, 2, 3])) error stop 1
end program preprocess_fypp_stdlib

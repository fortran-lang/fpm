program main
    use circle, only: circle_area, circle_name
    use square, only: square_area, square_name
    implicit none

    if (circle_area(2) /= 12) error stop 1
    if (square_area(2) /= 4) error stop 2
    if (circle_name() /= "circle") error stop 3
    if (square_name() /= "square") error stop 4
    print '(a)', "submodule_same_name: ok"
end program main

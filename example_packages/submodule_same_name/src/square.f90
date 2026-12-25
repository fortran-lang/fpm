module square
    implicit none

    interface
        module function square_area(r) result(area)
            integer, intent(in) :: r
            integer :: area
        end function square_area

        module function square_name() result(name)
            character(6) :: name
        end function square_name
    end interface

end module square

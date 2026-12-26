module circle
    implicit none

    interface
        module function circle_area(r) result(area)
            integer, intent(in) :: r
            integer :: area
        end function circle_area

        module function circle_name() result(name)
            character(6) :: name
        end function circle_name
    end interface

end module circle

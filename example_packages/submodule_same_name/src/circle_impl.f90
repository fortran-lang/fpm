! Both modules have a submodule "impl", which has a submodule "names"
submodule (circle) impl
    implicit none

    character(*), parameter :: shape_name = "circle"

contains

    module procedure circle_area
        area = 3*r**2
    end procedure circle_area

end submodule impl

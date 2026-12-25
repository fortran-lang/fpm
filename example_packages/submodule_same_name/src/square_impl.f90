! Both modules have a submodule "impl", which has a submodule "names"
submodule (square) impl
    implicit none

    character(*), parameter :: shape_name = "square"

contains

    module procedure square_area
        area = r**2
    end procedure square_area

end submodule impl

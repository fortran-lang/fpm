submodule (circle:impl) names
    implicit none

contains

    module procedure circle_name
        name = shape_name
    end procedure circle_name

end submodule names

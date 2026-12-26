submodule (square:impl) names
    implicit none

contains

    module procedure square_name
        name = shape_name
    end procedure square_name

end submodule names

module collections_common
    implicit none; private

    public :: ssize

contains

    pure integer function ssize(x) result(res)
        class(*), dimension(..), intent(in), optional :: x
        res = 0
        if (present(x)) res = size(x)
    end function
end module
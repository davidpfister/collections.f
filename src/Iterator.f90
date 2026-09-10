module collections_iterator
    implicit none; private

    type, abstract, public :: iterator
        private
        class(*), pointer, public :: current => null()
    contains
        procedure(move_next_x), deferred    :: move_next
        procedure(reset_x), deferred        :: reset
    end type

    abstract interface
        logical function move_next_x(this)
            import :: iterator
            implicit none
            class(iterator), target, intent(inout) :: this
        end function

        subroutine reset_x(this)
            import :: iterator
            implicit none
            class(iterator), intent(inout) :: this
        end subroutine
    end interface

end module
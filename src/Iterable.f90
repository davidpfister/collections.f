module collections_iterable
    use collections_iterator, only : iterator

    implicit none; private

    type, abstract, public :: iterable
    contains
        procedure(get_iterator_x), deferred, public :: get_iterator
    end type

    abstract interface
        function get_iterator_x(this) result(it)
            import
            implicit none
            class(iterable), target, intent(in) :: this
            class(iterator), allocatable :: it
        end function
    end interface
end module
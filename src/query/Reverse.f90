!> @file
!! @defgroup group_query_reverse Reverse
!! @ingroup group_query
module collections_query_reverse
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_array, only : array
    use collections_query_source, only : source_handle, borrowed_iterable

    implicit none; private

    public :: operator(.reverse.), reverse

    type :: reverse_node
        private
        class(*), pointer           :: value => null()
        type(reverse_node), pointer :: next => null()
    end type

    type, extends(iterable) :: reverse_query
        private
        type(source_handle) :: handle
    contains
        procedure, pass(this), public :: get_iterator => reverse_get_iterator
        final :: reverse_finalize
    end type

    type, extends(iterator) :: reverse_iterator
        private
        class(reverse_query), pointer   :: query => null()
        class(iterator), allocatable    :: source_iterator
        type(reverse_node), pointer     :: values => null()
        type(reverse_node), pointer     :: current_node => null()
        logical :: built = .false.
    contains
        procedure, pass(this), public :: move_next => reverse_move_next
        procedure, pass(this), public :: reset => reverse_reset
        final :: reverse_iterator_finalize
    end type

    interface operator(.reverse.)
        module procedure :: reverse_iterable
        module procedure :: reverse_array
        module procedure :: reverse_borrowed_iterable
    end interface

    interface reverse
        module procedure :: reverse_iterable
        module procedure :: reverse_array
        module procedure :: reverse_borrowed_iterable
    end interface

contains

    function reverse_iterable(source) result(res)
        class(iterable), intent(in) :: source
        type(reverse_query) :: res

        call res%handle%own(source)
    end function

    function reverse_borrowed_iterable(source) result(res)
        class(borrowed_iterable), intent(in) :: source
        type(reverse_query) :: res

        call res%handle%borrow(source%get())
    end function

    function reverse_array(values) result(res)
        class(*), intent(in) :: values(:)
        type(reverse_query) :: res

        call res%handle%own(array(values))
    end function

    function reverse_get_iterator(this) result(it)
        class(reverse_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        !private
        class(iterable), pointer :: source

        allocate(reverse_iterator :: it)
        select type (it)
        type is (reverse_iterator)
            it%query => this
            source => this%handle%get()
            if (associated(source)) then
                it%source_iterator = source%get_iterator()
            end if
        end select
    end function

    logical function reverse_move_next(this)
        class(reverse_iterator), target, intent(inout) :: this

        reverse_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%query)) return
        if (.not. allocated(this%source_iterator)) return
        if (.not. this%built) then
            call build_reverse(this)
        end if
        if (.not. associated(this%current_node)) return

        this%current => this%current_node%value
        this%current_node => this%current_node%next
        reverse_move_next = .true.
    end function

    subroutine build_reverse(this)
        class(reverse_iterator), intent(inout) :: this
        !private
        type(reverse_node), pointer :: node

        if (this%built) return
        do while (this%source_iterator%move_next())
            allocate(node)
            node%value => this%source_iterator%current
            node%next => this%values
            this%values => node
        end do
        this%current_node => this%values
        this%built = .true.
    end subroutine

    subroutine reverse_reset(this)
        class(reverse_iterator), intent(inout) :: this

        nullify(this%current)
        if (.not. this%built) return
        this%current_node => this%values
    end subroutine

    subroutine reverse_iterator_finalize(this)
        type(reverse_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)
        nullify(this%current_node)
        if (allocated(this%source_iterator)) then
            deallocate(this%source_iterator)
        end if
        call clear_values(this)
    end subroutine

    subroutine clear_values(this)
        class(reverse_iterator), intent(inout) :: this
        !private
        type(reverse_node), pointer :: node
        type(reverse_node), pointer :: next

        node => this%values

        do while (associated(node))
            next => node%next

            nullify(node%value)
            nullify(node%next)
            deallocate(node)
            node => next
        end do

        nullify(this%values)
        nullify(this%current_node)
    end subroutine

    subroutine reverse_finalize(this)
        type(reverse_query), intent(inout) :: this

    end subroutine
end module

!> @file
!! @defgroup group_query_distinct Distinct
!! @ingroup group_query
module collections_query_distinct
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_array, only : array
    use collections_query_source, only : source_handle, borrowed_iterable
    use collections_equatable, only : operator(.equals.)

    implicit none; private

    public :: operator(.distinct.), distinct

    type :: seen_node
        private
        class(*), pointer :: value => null()
        type(seen_node), pointer :: next => null()
    end type

    type, extends(iterable) :: distinct_query
        private
        type(source_handle) :: handle
    contains
        procedure, pass(this), public :: get_iterator => distinct_get_iterator
        final :: distinct_finalize
    end type

    type, extends(iterator) :: distinct_iterator
        private
        class(distinct_query), pointer :: query => null()
        class(iterator), allocatable :: source_iterator
        type(seen_node), pointer :: seen => null()
    contains
        procedure, pass(this), public :: move_next => distinct_move_next
        procedure, pass(this), public :: reset => distinct_reset
        final :: distinct_iterator_finalize
    end type

    interface operator(.distinct.)
        module procedure :: distinct_iterable
        module procedure :: distinct_array
        module procedure :: distinct_borrowed_iterable
    end interface

    interface distinct
        module procedure :: distinct_iterable
        module procedure :: distinct_array
        module procedure :: distinct_borrowed_iterable
    end interface

contains

    function distinct_iterable(source) result(res)
        class(iterable), intent(in) :: source
        type(distinct_query) :: res

        call res%handle%own(source)
    end function

    function distinct_borrowed_iterable(source) result(res)
        class(borrowed_iterable), intent(in) :: source
        type(distinct_query) :: res

        call res%handle%borrow(source%get())
    end function

    function distinct_array(values) result(res)
        class(*), intent(in) :: values(:)
        type(distinct_query) :: res

        call res%handle%own(array(values))
    end function

    function distinct_get_iterator(this) result(it)
        class(distinct_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        !private
        class(iterable), pointer :: source

        allocate(distinct_iterator :: it)

        select type (it)
        type is (distinct_iterator)
            it%query => this

            source => this%handle%get()

            if (associated(source)) then
                it%source_iterator = source%get_iterator()
            end if
        end select
    end function

    logical function distinct_move_next(this)
        class(distinct_iterator), target, intent(inout) :: this

        distinct_move_next = .false.
        nullify(this%current)

        if (.not. associated(this%query)) return
        if (.not. allocated(this%source_iterator)) return

        do while (this%source_iterator%move_next())
            if (.not. seen_value(this, this%source_iterator%current)) then
                call remember(this, this%source_iterator%current)

                this%current => this%source_iterator%current
                distinct_move_next = .true.
                return
            end if
        end do
    end function

    logical function seen_value(this, value)
        class(distinct_iterator), intent(in)    :: this
        class(*), pointer, intent(in)           :: value

        type(seen_node), pointer :: node

        seen_value = .false.

        node => this%seen
        do while (associated(node))
            if (node%value .equals. value) then
                seen_value = .true.
                return
            end if
            node => node%next
        end do
    end function

    subroutine remember(this, value)
        class(distinct_iterator), intent(inout) :: this
        class(*), pointer, intent(in)           :: value
        !private
        type(seen_node), pointer :: node

        allocate(node)

        node%value => value
        node%next => this%seen
        this%seen => node
    end subroutine

    subroutine distinct_reset(this)
        class(distinct_iterator), intent(inout) :: this

        nullify(this%current)

        if (allocated(this%source_iterator)) then
            call this%source_iterator%reset()
        end if

        call clear_seen(this)
    end subroutine

    subroutine clear_seen(this)
        class(distinct_iterator), intent(inout) :: this
        !private
        type(seen_node), pointer :: node
        type(seen_node), pointer :: next

        node => this%seen
        do while (associated(node))
            next => node%next
            nullify(node%value)
            nullify(node%next)
            deallocate(node)
            node => next
        end do

        nullify(this%seen)
    end subroutine

    subroutine distinct_iterator_finalize(this)
        type(distinct_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)

        if (allocated(this%source_iterator)) then
            deallocate(this%source_iterator)
        end if

        call clear_seen(this)
    end subroutine

    subroutine distinct_finalize(this)
        type(distinct_query), intent(inout) :: this

        ! Nothing to finalize.
    end subroutine
end module

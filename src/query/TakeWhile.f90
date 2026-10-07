!> @file
!! @defgroup group_query_takewhile TakeWhile
!! @ingroup group_query
module collections_query_take_while
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_array, only : array
    use collections_query_source, only : source_handle, borrowed_iterable
    use collections_common, only: function_predicate, predicate

    implicit none; private

    public :: operator(.takewhile.), takewhile, predicate

    type, extends(iterable) :: take_while_query
        private
        type(source_handle) :: handle
        type(predicate) :: p
    contains
        procedure, pass(this), public :: get_iterator => take_while_get_iterator
        final :: take_while_finalize
    end type

    type, extends(iterator) :: take_while_iterator
        private
        class(take_while_query), pointer :: query => null()
        class(iterator), allocatable :: source_iterator
        logical :: taking = .true.
    contains
        procedure, pass(this), public :: move_next => take_while_move_next
        procedure, pass(this), public :: reset => take_while_reset
        final :: take_while_iterator_finalize
    end type

    interface operator(.takewhile.)
        module procedure :: take_while_iterable
        module procedure :: take_while_array
        module procedure :: take_while_borrowed_iterable
    end interface

    interface takewhile
        module procedure :: take_while_iterable
        module procedure :: take_while_array
        module procedure :: take_while_borrowed_iterable
    end interface

contains

    function take_while_iterable(source, p) result(res)
        class(iterable), intent(in) :: source
        type(predicate), intent(in) :: p
        type(take_while_query) :: res

        call res%handle%own(source)
        res%p = p
    end function

    function take_while_borrowed_iterable(source, p) result(res)
        class(borrowed_iterable), intent(in) :: source
        type(predicate), intent(in) :: p
        type(take_while_query) :: res

        call res%handle%borrow(source%get())
        res%p = p
    end function

    function take_while_array(values, p) result(res)
        class(*), intent(in) :: values(:)
        type(predicate), intent(in) :: p
        type(take_while_query) :: res

        call res%handle%own(array(values))
        res%p = p
    end function

    function take_while_get_iterator(this) result(it)
        class(take_while_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        class(iterable), pointer :: source

        allocate(take_while_iterator :: it)

        select type (it)
        type is (take_while_iterator)
            it%query => this
            it%taking = .true.

            source => this%handle%get()

            if (associated(source)) then
                it%source_iterator = source%get_iterator()
            end if
        end select
    end function

    logical function take_while_move_next(this)
        class(take_while_iterator), target, intent(inout) :: this

        take_while_move_next = .false.
        nullify(this%current)

        if (.not. associated(this%query)) return
        if (.not. allocated(this%source_iterator)) return
        if (.not. this%taking) return
        if (.not. associated(this%query%p%apply)) return

        if (.not. this%source_iterator%move_next()) then
            this%taking = .false.
            return
        end if

        if (this%query%p%apply(this%source_iterator%current)) then
            this%current => this%source_iterator%current
            take_while_move_next = .true.
        else
            this%taking = .false.
        end if
    end function

    subroutine take_while_reset(this)
        class(take_while_iterator), intent(inout) :: this

        nullify(this%current)
        this%taking = .true.

        if (allocated(this%source_iterator)) then
            call this%source_iterator%reset()
        end if
    end subroutine

    subroutine take_while_iterator_finalize(this)
        type(take_while_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)

        if (allocated(this%source_iterator)) then
            deallocate(this%source_iterator)
        end if
    end subroutine

    subroutine take_while_finalize(this)
        type(take_while_query), intent(inout) :: this

        ! Nothing to finalize.
    end subroutine
end module

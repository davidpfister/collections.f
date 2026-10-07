!> @file
!! @defgroup group_query_skipwhile SkipWhile
!! @ingroup group_query
module collections_query_skip_while
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_array, only : array
    use collections_query_source, only : source_handle, borrowed_iterable
    use collections_common, only: function_predicate, predicate

    implicit none; private

    public :: operator(.skipwhile.), skipwhile, predicate

    type, extends(iterable) :: skip_while_query
        private
        type(source_handle) :: handle
        type(predicate) :: p
    contains
        procedure, pass(this), public :: get_iterator => skip_while_get_iterator
        final :: skip_while_finalize
    end type

    type, extends(iterator) :: skip_while_iterator
        private
        class(skip_while_query), pointer :: query => null()
        class(iterator), allocatable :: source_iterator
        logical :: skipping = .true.
    contains
        procedure, pass(this), public :: move_next => skip_while_move_next
        procedure, pass(this), public :: reset => skip_while_reset
        final :: skip_while_iterator_finalize
    end type

    interface operator(.skipwhile.)
        module procedure :: skip_while_iterable
        module procedure :: skip_while_array
        module procedure :: skip_while_borrowed_iterable
    end interface

    interface skipwhile
        module procedure :: skip_while_iterable
        module procedure :: skip_while_array
        module procedure :: skip_while_borrowed_iterable
    end interface

contains

    function skip_while_iterable(source, p) result(res)
        class(iterable), intent(in) :: source
        type(predicate), intent(in) :: p
        type(skip_while_query) :: res

        call res%handle%own(source)
        res%p = p
    end function

    function skip_while_borrowed_iterable(source, p) result(res)
        class(borrowed_iterable), intent(in) :: source
        type(predicate), intent(in) :: p
        type(skip_while_query) :: res

        call res%handle%borrow(source%get())
        res%p = p
    end function

    function skip_while_array(values, p) result(res)
        class(*), intent(in) :: values(:)
        type(predicate), intent(in) :: p
        type(skip_while_query) :: res

        call res%handle%own(array(values))
        res%p = p
    end function

    function skip_while_get_iterator(this) result(it)
        class(skip_while_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        class(iterable), pointer :: source

        allocate(skip_while_iterator :: it)
        select type (it)
        type is (skip_while_iterator)
            it%query => this
            it%skipping = .true.

            source => this%handle%get()

            if (associated(source)) then
                it%source_iterator = source%get_iterator()
            end if
        end select
    end function

    logical function skip_while_move_next(this)
        class(skip_while_iterator), target, intent(inout) :: this

        skip_while_move_next = .false.
        nullify(this%current)

        if (.not. associated(this%query)) return
        if (.not. allocated(this%source_iterator)) return
        if (.not. associated(this%query%p%apply)) return

        if (this%skipping) then
            do while (this%source_iterator%move_next())
                if (.not. this%query%p%apply(this%source_iterator%current)) then
                    this%skipping = .false.
                    this%current => this%source_iterator%current
                    skip_while_move_next = .true.
                    return
                end if
            end do

            return
        end if

        if (this%source_iterator%move_next()) then
            this%current => this%source_iterator%current
            skip_while_move_next = .true.
        end if
    end function

    subroutine skip_while_reset(this)
        class(skip_while_iterator), intent(inout) :: this

        nullify(this%current)
        this%skipping = .true.

        if (allocated(this%source_iterator)) then
            call this%source_iterator%reset()
        end if
    end subroutine

    subroutine skip_while_iterator_finalize(this)
        type(skip_while_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)

        if (allocated(this%source_iterator)) then
            deallocate(this%source_iterator)
        end if
    end subroutine

    subroutine skip_while_finalize(this)
        type(skip_while_query), intent(inout) :: this

        if (associated(this%p%apply)) nullify(this%p%apply)
    end subroutine

end module

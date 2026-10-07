!> @file
!! @defgroup group_query_take Take
!! @ingroup group_query
module collections_query_take
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_array, only : array
    use collections_query_source, only : source_handle, borrowed_iterable

    implicit none; private

    public :: operator(.take.), take

    type, extends(iterable) :: take_query
        private
        type(source_handle) :: handle
        integer :: n = 0
    contains
        procedure, pass(this), public :: get_iterator => take_get_iterator
        final :: take_finalize
    end type

    type, extends(iterator) :: take_iterator
        private
        class(take_query), pointer :: query => null()
        class(iterator), allocatable :: source_iterator
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => take_move_next
        procedure, pass(this), public :: reset => take_reset
        final :: take_iterator_finalize
    end type

    interface operator(.take.)
        module procedure :: take_iterable
        module procedure :: take_array
        module procedure :: take_borrowed_iterable
    end interface

    interface take
        module procedure :: take_iterable
        module procedure :: take_array
        module procedure :: take_borrowed_iterable
    end interface

contains

    function take_iterable(source, count) result(res)
        class(iterable), intent(in) :: source
        integer, intent(in) :: count
        type(take_query) :: res

        call res%handle%own(source)
        res%n = count
    end function

    function take_borrowed_iterable(source, count) result(res)
        class(borrowed_iterable), intent(in) :: source
        integer, intent(in) :: count
        type(take_query) :: res

        call res%handle%borrow(source%get())
        res%n = count
    end function

    function take_array(values, count) result(res)
        class(*), intent(in) :: values(:)
        integer, intent(in) :: count
        type(take_query) :: res

        call res%handle%own(array(values))
        res%n = count
    end function

    function take_get_iterator(this) result(it)
        class(take_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        class(iterable), pointer :: source

        allocate(take_iterator :: it)
        select type (it)
        type is (take_iterator)
            it%query => this
            it%remaining = max(0, this%n)

            source => this%handle%get()

            if (associated(source)) then
                it%source_iterator = source%get_iterator()
            end if
        end select
    end function

    logical function take_move_next(this)
        class(take_iterator), target, intent(inout) :: this

        take_move_next = .false.
        nullify(this%current)

        if (.not. associated(this%query)) return
        if (.not. allocated(this%source_iterator)) return
        if (this%remaining <= 0) return

        if (this%source_iterator%move_next()) then
            this%current => this%source_iterator%current
            this%remaining = this%remaining - 1
            take_move_next = .true.
        end if
    end function

    subroutine take_reset(this)
        class(take_iterator), intent(inout) :: this

        nullify(this%current)
        this%remaining = 0

        if (associated(this%query)) then
            this%remaining = max(0, this%query%n)
        end if

        if (allocated(this%source_iterator)) then
            call this%source_iterator%reset()
        end if
    end subroutine

    subroutine take_iterator_finalize(this)
        type(take_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)

        if (allocated(this%source_iterator)) then
            deallocate(this%source_iterator)
        end if
    end subroutine

    subroutine take_finalize(this)
        type(take_query), intent(inout) :: this

        ! Nothing to finalize.
    end subroutine

end module

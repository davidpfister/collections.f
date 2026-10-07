!> @file
!! @defgroup group_query_skip Skip
!! @ingroup group_query
module collections_query_skip
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_array, only : array
    use collections_query_source, only : source_handle, borrowed_iterable

    implicit none; private

    public :: operator(.skip.), skip

    type, extends(iterable) :: skip_query
        private
        type(source_handle) :: handle
        integer :: n = 0
    contains
        procedure, pass(this), public :: get_iterator => skip_get_iterator
        final :: skip_finalize
    end type

    type, extends(iterator) :: skip_iterator
        private
        class(skip_query), pointer :: query => null()
        class(iterator), allocatable :: source_iterator
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => skip_move_next
        procedure, pass(this), public :: reset => skip_reset
        final :: skip_iterator_finalize
    end type

    interface operator(.skip.)
        module procedure :: skip_iterable
        module procedure :: skip_array
        module procedure :: skip_borrowed_iterable
    end interface

    interface skip
        module procedure :: skip_iterable
        module procedure :: skip_array
        module procedure :: skip_borrowed_iterable
    end interface

contains

    function skip_iterable(source, count) result(res)
        class(iterable), intent(in) :: source
        integer, intent(in) :: count
        type(skip_query) :: res

        call res%handle%own(source)
        res%n = count
    end function

    function skip_borrowed_iterable(source, count) result(res)
        class(borrowed_iterable), intent(in) :: source
        integer, intent(in) :: count
        type(skip_query) :: res

        call res%handle%borrow(source%get())
        res%n = count
    end function

    function skip_array(values, count) result(res)
        class(*), intent(in) :: values(:)
        integer, intent(in) :: count
        type(skip_query) :: res

        call res%handle%own(array(values))
        res%n = count
    end function

    function skip_get_iterator(this) result(it)
        class(skip_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        class(iterable), pointer :: source

        allocate(skip_iterator :: it)
        select type (it)
        type is (skip_iterator)
            it%query => this
            it%remaining = this%n

            source => this%handle%get()

            if (associated(source)) then
                it%source_iterator = source%get_iterator()
            end if
        end select
    end function

    logical function skip_move_next(this)
        class(skip_iterator), target, intent(inout) :: this

        skip_move_next = .false.
        nullify(this%current)

        if (.not. associated(this%query)) return
        if (.not. allocated(this%source_iterator)) return

        do while (this%remaining > 0)
            if (.not. this%source_iterator%move_next()) return
            this%remaining = this%remaining - 1
        end do

        if (this%source_iterator%move_next()) then
            this%current => this%source_iterator%current
            skip_move_next = .true.
        end if
    end function

    subroutine skip_reset(this)
        class(skip_iterator), intent(inout) :: this

        nullify(this%current)
        this%remaining = 0

        if (associated(this%query)) then
            this%remaining = this%query%n
        end if

        if (allocated(this%source_iterator)) then
            call this%source_iterator%reset()
        end if
    end subroutine

    subroutine skip_iterator_finalize(this)
        type(skip_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)

        if (allocated(this%source_iterator)) then
            deallocate(this%source_iterator)
        end if
    end subroutine

    subroutine skip_finalize(this)
        type(skip_query), intent(inout) :: this

        ! Nothing to finalize.
    end subroutine

end module

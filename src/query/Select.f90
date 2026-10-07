!> @file
!! @defgroup group_query_select Select
!! @ingroup group_query
module collections_query_select
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_array, only : array
    use collections_query_source, only : source_handle, borrowed_iterable
    use collections_common, only: function_selector, selector

    implicit none; private

    public :: operator(.select.), select, selector

    type, extends(iterable) :: select_query
        private
        type(source_handle) :: handle
        type(selector) :: s
    contains
        procedure, pass(this), public :: get_iterator => select_get_iterator
        final :: select_finalize
    end type

    type, extends(iterator) :: select_iterator
        private
        class(select_query), pointer :: query => null()
        class(iterator), allocatable :: source_iterator
        class(*), allocatable :: value
    contains
        procedure, pass(this), public :: move_next => select_move_next
        procedure, pass(this), public :: reset => select_reset
        final :: select_iterator_finalize
    end type

    interface operator(.select.)
        module procedure :: select_iterable
        module procedure :: select_array
        module procedure :: select_borrow_iterable
    end interface

    interface select
        module procedure :: select_iterable
        module procedure :: select_array
        module procedure :: select_borrow_iterable
    end interface

contains

    function select_iterable(source, s) result(res)
        class(iterable), intent(in) :: source
        type(selector), intent(in)  :: s
        type(select_query) :: res

        call res%handle%own(source)
        res%s = s
    end function

    function select_borrow_iterable(source, s) result(res)
        class(borrowed_iterable), intent(in)  :: source
        type(selector), intent(in)          :: s
        type(select_query) :: res

        call res%handle%borrow(source%get())
        res%s = s
    end function

    function select_array(values, s) result(res)
        class(*), intent(in)        :: values(:)
        type(selector), intent(in)  :: s
        type(select_query) :: res

        call res%handle%own(array(values))
        res%s = s
    end function

    function select_get_iterator(this) result(it)
        class(select_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        !private
        class(iterable), pointer :: source

        allocate(select_iterator :: it)

        select type (it)
        type is (select_iterator)
            it%query => this
            source => this%handle%get()

            if (associated(source)) then
                it%source_iterator = source%get_iterator()
            end if
        end select
    end function

    logical function select_move_next(this)
        class(select_iterator), target, intent(inout) :: this

        select_move_next = .false.
        nullify(this%current)

        if (.not. associated(this%query)) return
        if (.not. allocated(this%source_iterator)) return
        if (.not. this%source_iterator%move_next()) return

        if (this%query%s%associated()) then
            if (allocated(this%value)) deallocate(this%value)

            this%value = this%query%s%apply(this%source_iterator%current)
            this%current => this%value
            select_move_next = .true.
        end if
    end function

    subroutine select_reset(this)
        class(select_iterator), intent(inout) :: this

        nullify(this%current)

        if (allocated(this%source_iterator)) then
            call this%source_iterator%reset()
        end if

        if (allocated(this%value)) then
            deallocate(this%value)
        end if
    end subroutine

    subroutine select_iterator_finalize(this)
        type(select_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)

        if (allocated(this%source_iterator)) then
            deallocate(this%source_iterator)
        end if

        if (allocated(this%value)) then
            deallocate(this%value)
        end if
    end subroutine

    subroutine select_finalize(this)
        type(select_query), intent(inout) :: this

        nullify(this%s%apply)
    end subroutine

end module

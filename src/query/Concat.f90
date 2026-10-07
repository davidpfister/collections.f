!> @file
!! @defgroup group_query_concat Concat
!! @ingroup group_query
module collections_query_concat
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_array, only : array
    use collections_query_source, only : source_handle, borrowed_iterable

    implicit none; private

    public :: operator(.concat.), concat

    type, extends(iterable) :: concat_query
        private
        type(source_handle) :: first_handle
        type(source_handle) :: second_handle
    contains
        procedure, pass(this), public :: get_iterator => concat_get_iterator
        final :: concat_finalize
    end type

    type, extends(iterator) :: concat_iterator
        private
        class(concat_query), pointer :: query => null()
        class(iterator), allocatable :: first_iterator
        class(iterator), allocatable :: second_iterator
        integer :: source = 1
    contains
        procedure, pass(this), public :: move_next => concat_move_next
        procedure, pass(this), public :: reset => concat_reset
        final :: concat_iterator_finalize
    end type

    interface operator(.concat.)
        module procedure :: concat_iterable_iterable
        module procedure :: concat_iterable_array
        module procedure :: concat_array_iterable
        module procedure :: concat_borrow_iterable_borrow_iterable
        module procedure :: concat_iterable_borrow_iterable
        module procedure :: concat_borrow_iterable_iterable
        module procedure :: concat_borrow_iterable_array
        module procedure :: concat_array_borrow_iterable
        module procedure :: concat_array_array
    end interface

    interface concat
        module procedure :: concat_iterable_iterable
        module procedure :: concat_iterable_array
        module procedure :: concat_array_iterable
        module procedure :: concat_borrow_iterable_borrow_iterable
        module procedure :: concat_iterable_borrow_iterable
        module procedure :: concat_borrow_iterable_iterable
        module procedure :: concat_borrow_iterable_array
        module procedure :: concat_array_borrow_iterable
        module procedure :: concat_array_array
    end interface

contains

    function concat_borrow_iterable_borrow_iterable(first, second) result(res)
        class(borrowed_iterable), intent(in) :: first
        class(borrowed_iterable), intent(in) :: second
        type(concat_query) :: res

        call res%first_handle%borrow(first%get())
        call res%second_handle%borrow(second%get())
    end function

    function concat_borrow_iterable_iterable(first, second) result(res)
        class(borrowed_iterable), intent(in)  :: first
        class(iterable), intent(in)         :: second
        type(concat_query) :: res

        call res%first_handle%borrow(first%get())
        call res%second_handle%own(second)
    end function

    function concat_iterable_borrow_iterable(first, second) result(res)
        class(iterable), intent(in)         :: first
        class(borrowed_iterable), intent(in)  :: second
        type(concat_query) :: res

        call res%first_handle%own(first)
        call res%second_handle%borrow(second%get())
    end function

    function concat_borrow_iterable_array(first, second) result(res)
        class(borrowed_iterable), intent(in) :: first
        class(*), intent(in)                :: second(:)
        type(concat_query) :: res

        call res%first_handle%borrow(first%get())
        call res%second_handle%own(array(second))
    end function

    function concat_array_borrow_iterable(first, second) result(res)
        class(*), intent(in)                :: first(:)
        class(borrowed_iterable), intent(in)  :: second
        type(concat_query) :: res

        call res%first_handle%own(array(first))
        call res%second_handle%borrow(second%get())
    end function

    function concat_iterable_iterable(first, second) result(res)
        class(iterable), intent(in) :: first
        class(iterable), intent(in) :: second
        type(concat_query) :: res

        call res%first_handle%own(first)
        call res%second_handle%own(second)
    end function

    function concat_iterable_array(first, second) result(res)
        class(iterable), intent(in) :: first
        class(*), intent(in)        :: second(:)
        type(concat_query) :: res

        call res%first_handle%own(first)
        call res%second_handle%own(array(second))
    end function

    function concat_array_iterable(first, second) result(res)
        class(*), intent(in)        :: first(:)
        class(iterable), intent(in) :: second
        type(concat_query) :: res

        call res%first_handle%own(array(first))
        call res%second_handle%own(second)
    end function

    function concat_array_array(first, second) result(res)
        class(*), intent(in) :: first(:)
        class(*), intent(in) :: second(:)
        type(concat_query) :: res

        call res%first_handle%own(array(first))
        call res%second_handle%own(array(second))
    end function

    function concat_get_iterator(this) result(it)
        class(concat_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        !private
        class(iterable), pointer :: first
        class(iterable), pointer :: second

        allocate(concat_iterator :: it)

        select type (it)
        type is (concat_iterator)
            it%query => this
            it%source = 1

            first => this%first_handle%get()
            if (associated(first)) then
                it%first_iterator = first%get_iterator()
            end if

            second => this%second_handle%get()
            if (associated(second)) then
                it%second_iterator = second%get_iterator()
            end if

            if (.not. compatible_types(it%first_iterator, it%second_iterator)) then
                error stop 'The two iterable objects are not compatible.'
            end if
        end select
    end function

    logical function concat_move_next(this)
        class(concat_iterator), target, intent(inout) :: this

        concat_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%query)) return

        if (this%source == 1) then
            if (allocated(this%first_iterator)) then
                if (this%first_iterator%move_next()) then
                    this%current => this%first_iterator%current
                    concat_move_next = .true.
                    return
                end if
            end if
            this%source = 2
        end if

        if (this%source == 2) then
            if (allocated(this%second_iterator)) then
                if (this%second_iterator%move_next()) then
                    this%current => this%second_iterator%current
                    concat_move_next = .true.
                    return
                end if
            end if
        end if
    end function

    subroutine concat_reset(this)
        class(concat_iterator), intent(inout) :: this

        nullify(this%current)
        this%source = 1

        if (allocated(this%first_iterator)) then
            call this%first_iterator%reset()
        end if

        if (allocated(this%second_iterator)) then
            call this%second_iterator%reset()
        end if
    end subroutine

    subroutine concat_iterator_finalize(this)
        type(concat_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)

        if (allocated(this%first_iterator)) then
            deallocate(this%first_iterator)
        end if

        if (allocated(this%second_iterator)) then
            deallocate(this%second_iterator)
        end if
    end subroutine

    subroutine concat_finalize(this)
        type(concat_query), intent(inout) :: this
    end subroutine

    logical function compatible_types(first, second) result(res)
        class(iterator), intent(inout) :: first
        class(iterator), intent(inout) :: second
        !private
        logical :: first_has_value
        logical :: second_has_value

        first_has_value = first%move_next()
        second_has_value = second%move_next()

        res = .true.

        if (first_has_value .and. second_has_value) then
            res = same_type_as(first%current, second%current)
        end if

        call first%reset()
        call second%reset()
    end function

end module

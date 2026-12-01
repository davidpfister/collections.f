!> @file
!! @defgroup group_query_concat Concat
!! @ingroup group_query
!! Appends one sequence to another.
!!
!! `.concat.` produces every element of its first operand, followed by every
!! element of its second operand, preserving the order within each of them.
!! Duplicates are kept; use `.distinct.` to remove them.
!!
!! Each operand can be an iterable (copied), an iterable wrapped by `borrow`
!! (referenced), or a native array (copied), in any combination.
!!
!! Both operands must produce elements of the same dynamic type. When an
!! iterator is created, the first element of each operand is compared with
!! `same_type_as`, and execution stops with an error if they differ. An empty
!! operand is compatible with anything. Only the first elements are checked.
!!
!! @section concat_examples Examples
!!
!! Concatenating two arrays:
!!
!! @code{.f90}
!! query = ([1, 2]) .concat. ([3, 4])
!! ! 1, 2, 3, 4
!! @endcode
!!
!! Appending padding values to a borrowed collection:
!!
!! @code{.f90}
!! type(list_real64), target :: samples
!!
!! query = borrow(samples) .concat. ([0.0_r8, 0.0_r8])
!! @endcode
!!
!! Merging two filtered sources and removing duplicates:
!!
!! @code{.f90}
!! query = .distinct. (((a) .where. (predicate(is_valid))) &
!!                     .concat. ((b) .where. (predicate(is_valid))))
!! @endcode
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

    !> Appends one sequence to another.
    !!
    !! Each operand can be an iterable, which the query copies; an iterable wrapped
    !! by `borrow`, which the query references; or a native array, which the query
    !! copies. All nine combinations are supported.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! query = first .concat. second
    !! query = borrow(first) .concat. second
    !! query = first .concat. ([4, 5, 6])
    !! query = ([1, 2, 3]) .concat. borrow(second)
    !! @endcode
    !!
    !! @ingroup group_query_concat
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

    !> Generic function form of `.concat.`.
    !!
    !! Accepts the same arguments as the operator and returns the same query.
    !!
    !! @ingroup group_query_concat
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

    !> Concatenates two borrowed iterables.
    !!
    !! The first sequence is borrowed and must outlive the query.
    !! The second sequence is borrowed and must outlive the query.
    !!
    !! @param[in] first
    !! Iterable wrapped by `borrow`.
    !! @param[in] second
    !! Iterable wrapped by `borrow`.
    !! @return A lazily evaluated query producing the elements of `first`, then those of `second`.
    !!
    !! @ingroup group_query_concat
    function concat_borrow_iterable_borrow_iterable(first, second) result(res)
        class(borrowed_iterable), intent(in) :: first
        class(borrowed_iterable), intent(in) :: second
        type(concat_query) :: res

        call res%first_handle%borrow(first%get())
        call res%second_handle%borrow(second%get())
    end function

    !> Concatenates a borrowed iterable and an iterable.
    !!
    !! The first sequence is borrowed and must outlive the query.
    !! The second sequence is copied into the query.
    !!
    !! @param[in] first
    !! Iterable wrapped by `borrow`.
    !! @param[in] second
    !! Iterable providing the elements.
    !! @return A lazily evaluated query producing the elements of `first`, then those of `second`.
    !!
    !! @ingroup group_query_concat
    function concat_borrow_iterable_iterable(first, second) result(res)
        class(borrowed_iterable), intent(in)  :: first
        class(iterable), intent(in)         :: second
        type(concat_query) :: res

        call res%first_handle%borrow(first%get())
        call res%second_handle%own(second)
    end function

    !> Concatenates an iterable and a borrowed iterable.
    !!
    !! The first sequence is copied into the query.
    !! The second sequence is borrowed and must outlive the query.
    !!
    !! @param[in] first
    !! Iterable providing the elements.
    !! @param[in] second
    !! Iterable wrapped by `borrow`.
    !! @return A lazily evaluated query producing the elements of `first`, then those of `second`.
    !!
    !! @ingroup group_query_concat
    function concat_iterable_borrow_iterable(first, second) result(res)
        class(iterable), intent(in)         :: first
        class(borrowed_iterable), intent(in)  :: second
        type(concat_query) :: res

        call res%first_handle%own(first)
        call res%second_handle%borrow(second%get())
    end function

    !> Concatenates a borrowed iterable and an array.
    !!
    !! The first sequence is borrowed and must outlive the query.
    !! The second array is copied into the query.
    !!
    !! @param[in] first
    !! Iterable wrapped by `borrow`.
    !! @param[in] second
    !! Array providing the elements, in array order.
    !! @return A lazily evaluated query producing the elements of `first`, then those of `second`.
    !!
    !! @ingroup group_query_concat
    function concat_borrow_iterable_array(first, second) result(res)
        class(borrowed_iterable), intent(in) :: first
        class(*), intent(in)                :: second(:)
        type(concat_query) :: res

        call res%first_handle%borrow(first%get())
        call res%second_handle%own(array(second))
    end function

    !> Concatenates an array and a borrowed iterable.
    !!
    !! The first array is copied into the query.
    !! The second sequence is borrowed and must outlive the query.
    !!
    !! @param[in] first
    !! Array providing the elements, in array order.
    !! @param[in] second
    !! Iterable wrapped by `borrow`.
    !! @return A lazily evaluated query producing the elements of `first`, then those of `second`.
    !!
    !! @ingroup group_query_concat
    function concat_array_borrow_iterable(first, second) result(res)
        class(*), intent(in)                :: first(:)
        class(borrowed_iterable), intent(in)  :: second
        type(concat_query) :: res

        call res%first_handle%own(array(first))
        call res%second_handle%borrow(second%get())
    end function

    !> Concatenates two iterables.
    !!
    !! The first sequence is copied into the query.
    !! The second sequence is copied into the query.
    !!
    !! @param[in] first
    !! Iterable providing the elements.
    !! @param[in] second
    !! Iterable providing the elements.
    !! @return A lazily evaluated query producing the elements of `first`, then those of `second`.
    !!
    !! @ingroup group_query_concat
    function concat_iterable_iterable(first, second) result(res)
        class(iterable), intent(in) :: first
        class(iterable), intent(in) :: second
        type(concat_query) :: res

        call res%first_handle%own(first)
        call res%second_handle%own(second)
    end function

    !> Concatenates an iterable and an array.
    !!
    !! The first sequence is copied into the query.
    !! The second array is copied into the query.
    !!
    !! @param[in] first
    !! Iterable providing the elements.
    !! @param[in] second
    !! Array providing the elements, in array order.
    !! @return A lazily evaluated query producing the elements of `first`, then those of `second`.
    !!
    !! @ingroup group_query_concat
    function concat_iterable_array(first, second) result(res)
        class(iterable), intent(in) :: first
        class(*), intent(in)        :: second(:)
        type(concat_query) :: res

        call res%first_handle%own(first)
        call res%second_handle%own(array(second))
    end function

    !> Concatenates an array and an iterable.
    !!
    !! The first array is copied into the query.
    !! The second sequence is copied into the query.
    !!
    !! @param[in] first
    !! Array providing the elements, in array order.
    !! @param[in] second
    !! Iterable providing the elements.
    !! @return A lazily evaluated query producing the elements of `first`, then those of `second`.
    !!
    !! @ingroup group_query_concat
    function concat_array_iterable(first, second) result(res)
        class(*), intent(in)        :: first(:)
        class(iterable), intent(in) :: second
        type(concat_query) :: res

        call res%first_handle%own(array(first))
        call res%second_handle%own(second)
    end function

    !> Concatenates two arrays.
    !!
    !! The first array is copied into the query.
    !! The second array is copied into the query.
    !!
    !! @param[in] first
    !! Array providing the elements, in array order.
    !! @param[in] second
    !! Array providing the elements, in array order.
    !! @return A lazily evaluated query producing the elements of `first`, then those of `second`.
    !!
    !! @ingroup group_query_concat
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

    !> @private
    !! Determines whether two sequences produce elements of the same type.
    !!
    !! The first element of each iterator is read and compared with
    !! `same_type_as`, then both iterators are reset. Empty sequences are
    !! considered compatible with any sequence.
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

!> @file
!! @defgroup group_query_distinct Distinct
!! @ingroup group_query
!! Removes duplicate elements from a sequence.
!!
!! `.distinct.` produces each distinct element of its source once, keeping the
!! first occurrence and preserving the source order.
!!
!! Two elements are considered equal according to `.equals.` (see
!! @ref group_equatable): they must have the same dynamic type, and equal values
!! for intrinsic types or `equals` returning `.true.` for `equatable` types.
!! Values of different types are always distinct, for example `1` and `1.0`.
!!
!! Each iterator remembers the elements it has already produced. Membership is
!! determined by comparing each new element with every remembered one, so a
!! traversal takes quadratic time in the number of distinct elements. The
!! remembered elements are references to the source elements, not copies, and
!! are forgotten when the iterator is reset.
!!
!! `.distinct.` is a unary operator and binds tighter than binary operators:
!! `.distinct. a .take. 3` is evaluated as `(.distinct. a) .take. 3`.
!!
!! @section distinct_examples Examples
!!
!! Removing duplicates from an array:
!!
!! @code{.f90}
!! query = .distinct. [1, 2, 1, 3, 2]
!! ! 1, 2, 3
!! @endcode
!!
!! Counting distinct values of a collection without copying it:
!!
!! @code{.f90}
!! type(list_string), target :: tags
!!
!! query = .distinct. borrow(tags)
!! n = query%count()
!! @endcode
!!
!! Deduplicating projected values:
!!
!! @code{.f90}
!! query = .distinct. ((orders) .select. (selector(get_customer)))
!! @endcode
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

    !> Removes duplicate elements from a sequence.
    !!
    !! Overloads accept:
    !! - an iterable, which the query copies;
    !! - an iterable wrapped by `borrow`, which the query references;
    !! - a native array, which the query copies.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! query = .distinct. source
    !! query = .distinct. borrow(source)
    !! query = .distinct. [1, 2, 1]
    !! @endcode
    !!
    !! @ingroup group_query_distinct
    interface operator(.distinct.)
        module procedure :: distinct_iterable
        module procedure :: distinct_array
        module procedure :: distinct_borrowed_iterable
    end interface

    !> Generic function form of `.distinct.`.
    !!
    !! Accepts the same argument as the operator and returns the same query.
    !!
    !! @ingroup group_query_distinct
    interface distinct
        module procedure :: distinct_iterable
        module procedure :: distinct_array
        module procedure :: distinct_borrowed_iterable
    end interface

contains

    !> Removes duplicates from an iterable that the query owns.
    !!
    !! The source is copied into the query, which therefore remains valid after
    !! the original goes out of scope. Later changes to the original are not visible
    !! through the query.
    !!
    !! @param[in] source
    !! Source sequence.
    !! @return A lazily evaluated query over a copy of `source`.
    !!
    !! @ingroup group_query_distinct
    function distinct_iterable(source) result(res)
        class(iterable), intent(in) :: source
        type(distinct_query) :: res

        call res%handle%own(source)
    end function

    !> Removes duplicates from a borrowed iterable.
    !!
    !! The query references the iterable wrapped by `borrow` instead of copying
    !! it. The original must outlive the query, and changes made to it are visible
    !! the next time the query is traversed.
    !!
    !! @param[in] source
    !! Iterable wrapped by `borrow`.
    !! @return A lazily evaluated query referencing the borrowed iterable.
    !!
    !! @ingroup group_query_distinct
    function distinct_borrowed_iterable(source) result(res)
        class(borrowed_iterable), intent(in) :: source
        type(distinct_query) :: res

        call res%handle%borrow(source%get())
    end function

    !> Removes duplicates from a native array.
    !!
    !! The array is copied into an `array` iterable owned by the query.
    !!
    !! @param[in] values
    !! Array providing the source elements, in array order.
    !! @return A lazily evaluated query over a copy of `values`.
    !!
    !! @ingroup group_query_distinct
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

    !> @private
    !! Determines whether an equal element has already been produced.
    !!
    !! The iterator keeps the produced elements in a singly linked list of
    !! references (`seen_node`). The list is searched linearly with `.equals.`;
    !! this keeps the implementation independent of hashing support for the
    !! element types, at the cost of quadratic overall complexity.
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

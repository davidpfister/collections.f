!> @file
!! @defgroup group_query_takewhile TakeWhile
!! @ingroup group_query
!! Produces the leading elements of a sequence that satisfy a predicate.
!!
!! `.takewhile.` produces elements from the start of its source as long as a
!! `predicate` returns `.true.`. The sequence ends at the first element for
!! which the predicate returns `.false.`; that element and all following ones
!! are not produced, even if some of them would satisfy the predicate.
!!
!! The source is read only up to the first rejected element. If the predicate
!! wrapper is not associated with a procedure, the query produces no elements.
!!
!! @section takewhile_examples Examples
!!
!! Taking a leading run of small values:
!!
!! @code{.f90}
!! query = ([1, 2, 7, 1, 9]) .takewhile. predicate(is_small)   ! small: < 5
!! ! 1, 2
!! @endcode
!!
!! Reading records until a terminator:
!!
!! @code{.f90}
!! query = (borrow(tokens)) .takewhile. predicate(is_not_end_marker)
!! @endcode
!!
!! Combining with `.skipwhile.` to extract a delimited block:
!!
!! @code{.f90}
!! query = (lines) &
!!       .skipwhile. (predicate(is_not_begin)) &
!!       .skip.      1 &
!!       .takewhile. (predicate(is_not_end))
!! @endcode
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

    !> Produces the leading elements of a sequence while a predicate holds.
    !!
    !! Overloads accept:
    !! - an iterable, which the query copies;
    !! - an iterable wrapped by `borrow`, which the query references;
    !! - a native array, which the query copies.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! query = source .takewhile. predicate(f)
    !! query = borrow(source) .takewhile. predicate(f)
    !! query = ([1, 2, 3]) .takewhile. predicate(f)
    !! @endcode
    !!
    !! @ingroup group_query_takewhile
    interface operator(.takewhile.)
        module procedure :: take_while_iterable
        module procedure :: take_while_array
        module procedure :: take_while_borrowed_iterable
    end interface

    !> Generic function form of `.takewhile.`.
    !!
    !! Accepts the same arguments as the operator and returns the same query.
    !!
    !! @ingroup group_query_takewhile
    interface takewhile
        module procedure :: take_while_iterable
        module procedure :: take_while_array
        module procedure :: take_while_borrowed_iterable
    end interface

contains

    !> Applies `.takewhile.` to an iterable that the query owns.
    !!
    !! The source is copied into the query, which therefore remains valid after
    !! the original goes out of scope. Later changes to the original are not visible
    !! through the query.
    !!
    !! @param[in] source
    !! Source sequence.
    !! @param[in] p
    !! Predicate identifying the leading elements to produce.
    !! @return A lazily evaluated query over a copy of `source`.
    !!
    !! @ingroup group_query_takewhile
    function take_while_iterable(source, p) result(res)
        class(iterable), intent(in) :: source
        type(predicate), intent(in) :: p
        type(take_while_query) :: res

        call res%handle%own(source)
        res%p = p
    end function

    !> Applies `.takewhile.` to a borrowed iterable.
    !!
    !! The query references the iterable wrapped by `borrow` instead of copying
    !! it. The original must outlive the query, and changes made to it are visible
    !! the next time the query is traversed.
    !!
    !! @param[in] source
    !! Iterable wrapped by `borrow`.
    !! @param[in] p
    !! Predicate identifying the leading elements to produce.
    !! @return A lazily evaluated query referencing the borrowed iterable.
    !!
    !! @ingroup group_query_takewhile
    function take_while_borrowed_iterable(source, p) result(res)
        class(borrowed_iterable), intent(in) :: source
        type(predicate), intent(in) :: p
        type(take_while_query) :: res

        call res%handle%borrow(source%get())
        res%p = p
    end function

    !> Applies `.takewhile.` to a native array.
    !!
    !! The array is copied into an `array` iterable owned by the query.
    !!
    !! @param[in] values
    !! Array providing the source elements, in array order.
    !! @param[in] p
    !! Predicate identifying the leading elements to produce.
    !! @return A lazily evaluated query over a copy of `values`.
    !!
    !! @ingroup group_query_takewhile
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

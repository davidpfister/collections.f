!> @file
!! @defgroup group_query_skipwhile SkipWhile
!! @ingroup group_query
!! Bypasses the leading elements of a sequence that satisfy a predicate.
!!
!! `.skipwhile.` discards elements from the start of its source as long as a
!! `predicate` returns `.true.`. The first element for which the predicate
!! returns `.false.` is produced, followed by every remaining element.
!!
!! Unlike `.where.`, the predicate is only consulted for the leading elements:
!! once it has returned `.false.`, later elements are produced without being
!! tested, even if they would satisfy it. If the predicate wrapper is not
!! associated with a procedure, the query produces no elements.
!!
!! @section skipwhile_examples Examples
!!
!! Skipping a leading run of small values:
!!
!! @code{.f90}
!! query = ([1, 2, 7, 1, 9]) .skipwhile. predicate(is_small)   ! small: < 5
!! ! 7, 1, 9
!! @endcode
!!
!! Ignoring header lines of a text source:
!!
!! @code{.f90}
!! query = (borrow(lines)) &
!!       .skipwhile. (predicate(is_comment)) &
!!       .select.    (selector(parse_record))
!! @endcode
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

    !> Bypasses the leading elements of a sequence while a predicate holds.
    !!
    !! Overloads accept:
    !! - an iterable, which the query copies;
    !! - an iterable wrapped by `borrow`, which the query references;
    !! - a native array, which the query copies.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! query = source .skipwhile. predicate(f)
    !! query = borrow(source) .skipwhile. predicate(f)
    !! query = ([1, 2, 3]) .skipwhile. predicate(f)
    !! @endcode
    !!
    !! @ingroup group_query_skipwhile
    interface operator(.skipwhile.)
        module procedure :: skip_while_iterable
        module procedure :: skip_while_array
        module procedure :: skip_while_borrowed_iterable
    end interface

    !> Generic function form of `.skipwhile.`.
    !!
    !! Accepts the same arguments as the operator and returns the same query.
    !!
    !! @ingroup group_query_skipwhile
    interface skipwhile
        module procedure :: skip_while_iterable
        module procedure :: skip_while_array
        module procedure :: skip_while_borrowed_iterable
    end interface

contains

    !> Applies `.skipwhile.` to an iterable that the query owns.
    !!
    !! The source is copied into the query, which therefore remains valid after
    !! the original goes out of scope. Later changes to the original are not visible
    !! through the query.
    !!
    !! @param[in] source
    !! Source sequence.
    !! @param[in] p
    !! Predicate identifying the leading elements to bypass.
    !! @return A lazily evaluated query over a copy of `source`.
    !!
    !! @ingroup group_query_skipwhile
    function skip_while_iterable(source, p) result(res)
        class(iterable), intent(in) :: source
        type(predicate), intent(in) :: p
        type(skip_while_query) :: res

        call res%handle%own(source)
        res%p = p
    end function

    !> Applies `.skipwhile.` to a borrowed iterable.
    !!
    !! The query references the iterable wrapped by `borrow` instead of copying
    !! it. The original must outlive the query, and changes made to it are visible
    !! the next time the query is traversed.
    !!
    !! @param[in] source
    !! Iterable wrapped by `borrow`.
    !! @param[in] p
    !! Predicate identifying the leading elements to bypass.
    !! @return A lazily evaluated query referencing the borrowed iterable.
    !!
    !! @ingroup group_query_skipwhile
    function skip_while_borrowed_iterable(source, p) result(res)
        class(borrowed_iterable), intent(in) :: source
        type(predicate), intent(in) :: p
        type(skip_while_query) :: res

        call res%handle%borrow(source%get())
        res%p = p
    end function

    !> Applies `.skipwhile.` to a native array.
    !!
    !! The array is copied into an `array` iterable owned by the query.
    !!
    !! @param[in] values
    !! Array providing the source elements, in array order.
    !! @param[in] p
    !! Predicate identifying the leading elements to bypass.
    !! @return A lazily evaluated query over a copy of `values`.
    !!
    !! @ingroup group_query_skipwhile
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

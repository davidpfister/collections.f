!> @file
!! @defgroup group_query_take Take
!! @ingroup group_query
!! Limits a sequence to a fixed number of leading elements.
!!
!! `.take. n` produces at most the first `n` elements of its source, in their
!! original order.
!!
!! Semantics:
!! - a count of zero or less produces no element;
!! - a count greater than the source length produces every element;
!! - the source is read only as far as needed, which makes `.take.` suitable for
!!   limiting the work done by an expensive pipeline.
!!
!! @section take_examples Examples
!!
!! Taking the first three values:
!!
!! @code{.f90}
!! query = ([1, 2, 3, 4, 5]) .take. 3
!! ! 1, 2, 3
!! @endcode
!!
!! Finding the first matches only:
!!
!! @code{.f90}
!! query = (borrow(candidates)) .where. (predicate(is_valid)) .take. 10
!! @endcode
!!
!! Extracting a range together with `.skip.`:
!!
!! @code{.f90}
!! query = (values) .skip. 10 .take. 5   ! elements 11 to 15
!! @endcode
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

    !> Limits a sequence to its first `count` elements.
    !!
    !! Overloads accept:
    !! - an iterable, which the query copies;
    !! - an iterable wrapped by `borrow`, which the query references;
    !! - a native array, which the query copies.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! query = source .take. count
    !! query = borrow(source) .take. count
    !! query = ([1, 2, 3]) .take. count
    !! @endcode
    !!
    !! @ingroup group_query_take
    interface operator(.take.)
        module procedure :: take_iterable
        module procedure :: take_array
        module procedure :: take_borrowed_iterable
    end interface

    !> Generic function form of `.take.`.
    !!
    !! Accepts the same arguments as the operator and returns the same query.
    !!
    !! @ingroup group_query_take
    interface take
        module procedure :: take_iterable
        module procedure :: take_array
        module procedure :: take_borrowed_iterable
    end interface

contains

    !> Applies `.take.` to an iterable that the query owns.
    !!
    !! The source is copied into the query, which therefore remains valid after
    !! the original goes out of scope. Later changes to the original are not visible
    !! through the query.
    !!
    !! @param[in] source
    !! Source sequence.
    !! @param[in] count
    !! Maximum number of elements to produce. Values of zero or less produce an empty sequence.
    !! @return A lazily evaluated query over a copy of `source`.
    !!
    !! @ingroup group_query_take
    function take_iterable(source, count) result(res)
        class(iterable), intent(in) :: source
        integer, intent(in) :: count
        type(take_query) :: res

        call res%handle%own(source)
        res%n = count
    end function

    !> Applies `.take.` to a borrowed iterable.
    !!
    !! The query references the iterable wrapped by `borrow` instead of copying
    !! it. The original must outlive the query, and changes made to it are visible
    !! the next time the query is traversed.
    !!
    !! @param[in] source
    !! Iterable wrapped by `borrow`.
    !! @param[in] count
    !! Maximum number of elements to produce. Values of zero or less produce an empty sequence.
    !! @return A lazily evaluated query referencing the borrowed iterable.
    !!
    !! @ingroup group_query_take
    function take_borrowed_iterable(source, count) result(res)
        class(borrowed_iterable), intent(in) :: source
        integer, intent(in) :: count
        type(take_query) :: res

        call res%handle%borrow(source%get())
        res%n = count
    end function

    !> Applies `.take.` to a native array.
    !!
    !! The array is copied into an `array` iterable owned by the query.
    !!
    !! @param[in] values
    !! Array providing the source elements, in array order.
    !! @param[in] count
    !! Maximum number of elements to produce. Values of zero or less produce an empty sequence.
    !! @return A lazily evaluated query over a copy of `values`.
    !!
    !! @ingroup group_query_take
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

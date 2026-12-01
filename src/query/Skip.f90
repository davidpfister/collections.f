!> @file
!! @defgroup group_query_skip Skip
!! @ingroup group_query
!! Bypasses a fixed number of leading elements of a sequence.
!!
!! `.skip. n` produces the elements of its source that follow the first `n`
!! ones, in their original order.
!!
!! Semantics:
!! - a count of zero or less produces every element of the source;
!! - a count greater than or equal to the source length produces no element;
!! - the leading elements are read and discarded lazily, on the first call to
!!   `move_next`, and again after each `reset`.
!!
!! `.skip.` is commonly combined with `.take.` to extract a range of elements,
!! for example a page of results.
!!
!! @section skip_examples Examples
!!
!! Skipping the first two values:
!!
!! @code{.f90}
!! query = ([1, 2, 3, 4, 5]) .skip. 2
!! ! 3, 4, 5
!! @endcode
!!
!! Paging through a collection:
!!
!! @code{.f90}
!! query = borrow(rows) .skip. (page - 1) * page_size .take. page_size
!! @endcode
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

    !> Bypasses the first `count` elements of a sequence.
    !!
    !! Overloads accept:
    !! - an iterable, which the query copies;
    !! - an iterable wrapped by `borrow`, which the query references;
    !! - a native array, which the query copies.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! query = source .skip. count
    !! query = borrow(source) .skip. count
    !! query = ([1, 2, 3]) .skip. count
    !! @endcode
    !!
    !! @ingroup group_query_skip
    interface operator(.skip.)
        module procedure :: skip_iterable
        module procedure :: skip_array
        module procedure :: skip_borrowed_iterable
    end interface

    !> Generic function form of `.skip.`.
    !!
    !! Accepts the same arguments as the operator and returns the same query.
    !!
    !! @ingroup group_query_skip
    interface skip
        module procedure :: skip_iterable
        module procedure :: skip_array
        module procedure :: skip_borrowed_iterable
    end interface

contains

    !> Applies `.skip.` to an iterable that the query owns.
    !!
    !! The source is copied into the query, which therefore remains valid after
    !! the original goes out of scope. Later changes to the original are not visible
    !! through the query.
    !!
    !! @param[in] source
    !! Source sequence.
    !! @param[in] count
    !! Number of leading elements to bypass. Values of zero or less bypass nothing.
    !! @return A lazily evaluated query over a copy of `source`.
    !!
    !! @ingroup group_query_skip
    function skip_iterable(source, count) result(res)
        class(iterable), intent(in) :: source
        integer, intent(in) :: count
        type(skip_query) :: res

        call res%handle%own(source)
        res%n = count
    end function

    !> Applies `.skip.` to a borrowed iterable.
    !!
    !! The query references the iterable wrapped by `borrow` instead of copying
    !! it. The original must outlive the query, and changes made to it are visible
    !! the next time the query is traversed.
    !!
    !! @param[in] source
    !! Iterable wrapped by `borrow`.
    !! @param[in] count
    !! Number of leading elements to bypass. Values of zero or less bypass nothing.
    !! @return A lazily evaluated query referencing the borrowed iterable.
    !!
    !! @ingroup group_query_skip
    function skip_borrowed_iterable(source, count) result(res)
        class(borrowed_iterable), intent(in) :: source
        integer, intent(in) :: count
        type(skip_query) :: res

        call res%handle%borrow(source%get())
        res%n = count
    end function

    !> Applies `.skip.` to a native array.
    !!
    !! The array is copied into an `array` iterable owned by the query.
    !!
    !! @param[in] values
    !! Array providing the source elements, in array order.
    !! @param[in] count
    !! Number of leading elements to bypass. Values of zero or less bypass nothing.
    !! @return A lazily evaluated query over a copy of `values`.
    !!
    !! @ingroup group_query_skip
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

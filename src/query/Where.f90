!> @file
!! @defgroup group_query_where Where
!! @ingroup group_query
!! Filters a sequence with a predicate.
!!
!! `.where.` produces the elements of its source for which a `predicate` returns
!! `.true.`, in their original order. Elements that do not satisfy the predicate
!! are skipped.
!!
!! The predicate is evaluated lazily, once per source element, while the
!! resulting iterator advances; building the query does not evaluate it. Each
!! traversal evaluates the predicate again, so a predicate should not rely on
!! side effects. If the predicate wrapper is not associated with a procedure,
!! the query produces no elements.
!!
!! Produced elements are not copied: `current` references the element held by
!! the source.
!!
!! @section where_examples Examples
!!
!! Keeping the even values of an array:
!!
!! @code{.f90}
!! query = ([1, 2, 3, 4, 5, 6]) .where. predicate(is_even)
!! ! 2, 4, 6
!! @endcode
!!
!! Filtering a collection and counting the matches:
!!
!! @code{.f90}
!! type(list_int32) :: values
!!
!! values = list_int32([7, 12, 3, 40])
!! query = values .where. predicate(is_large)
!! n = query%count()
!! @endcode
!!
!! Combining several filters with other operations:
!!
!! @code{.f90}
!! query = (borrow(measurements)) &
!!       .where.  (predicate(is_valid)) &
!!       .where.  (predicate(is_outlier)) &
!!       .select. (selector(to_report))
!! @endcode
!!
!! with a predicate such as:
!!
!! @code{.f90}
!! logical function is_even(value)
!!     class(*), intent(in) :: value
!!     is_even = .false.
!!     select type (value)
!!     type is (integer)
!!         is_even = mod(value, 2) == 0
!!     end select
!! end function
!! @endcode
module collections_query_where
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_array, only : array
    use collections_query_source, only : source_handle, borrowed_iterable
    use collections_common, only: function_predicate, predicate

    implicit none; private

    public :: operator(.where.), where, predicate

    type, extends(iterable) :: where_query
        private
        type(source_handle) :: handle
        type(predicate) :: p
    contains
        procedure, pass(this), public :: get_iterator => where_get_iterator
        final :: where_finalize
    end type

    type, extends(iterator) :: where_iterator
        private
        class(where_query), pointer :: query => null()
        class(iterator), allocatable :: source_iterator
    contains
        procedure, pass(this), public :: move_next => where_move_next
        procedure, pass(this), public :: reset => where_reset
        final :: where_iterator_finalize
    end type

    !> Filters a sequence, keeping the elements that satisfy a predicate.
    !!
    !! Overloads accept:
    !! - an iterable, which the query copies;
    !! - an iterable wrapped by `borrow`, which the query references;
    !! - a native array, which the query copies.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! query = source .where. predicate(f)
    !! query = borrow(source) .where. predicate(f)
    !! query = ([1, 2, 3]) .where. predicate(f)
    !! @endcode
    !!
    !! @ingroup group_query_where
    interface operator(.where.)
        module procedure :: where_iterable
        module procedure :: where_array
        module procedure :: where_borrowed_iterable
    end interface

    !> Generic function form of `.where.`.
    !!
    !! Accepts the same arguments as the operator and returns the same query.
    !!
    !! @ingroup group_query_where
    interface where
        module procedure :: where_iterable
        module procedure :: where_array
        module procedure :: where_borrowed_iterable
    end interface

contains

    !> Applies `.where.` to an iterable that the query owns.
    !!
    !! The source is copied into the query, which therefore remains valid after
    !! the original goes out of scope. Later changes to the original are not visible
    !! through the query.
    !!
    !! @param[in] source
    !! Source sequence.
    !! @param[in] p
    !! Predicate selecting the elements to keep.
    !! @return A lazily evaluated query over a copy of `source`.
    !!
    !! @ingroup group_query_where
    function where_iterable(source, p) result(res)
        class(iterable), intent(in) :: source
        type(predicate), intent(in) :: p
        type(where_query) :: res

        call res%handle%own(source)
        res%p = p
    end function

    !> Applies `.where.` to a borrowed iterable.
    !!
    !! The query references the iterable wrapped by `borrow` instead of copying
    !! it. The original must outlive the query, and changes made to it are visible
    !! the next time the query is traversed.
    !!
    !! @param[in] source
    !! Iterable wrapped by `borrow`.
    !! @param[in] p
    !! Predicate selecting the elements to keep.
    !! @return A lazily evaluated query referencing the borrowed iterable.
    !!
    !! @ingroup group_query_where
    function where_borrowed_iterable(source, p) result(res)
        class(borrowed_iterable), intent(in)    :: source
        type(predicate), intent(in)             :: p
        type(where_query) :: res

        call res%handle%borrow(source%get())
        res%p = p
    end function

    !> Applies `.where.` to a native array.
    !!
    !! The array is copied into an `array` iterable owned by the query.
    !!
    !! @param[in] values
    !! Array providing the source elements, in array order.
    !! @param[in] p
    !! Predicate selecting the elements to keep.
    !! @return A lazily evaluated query over a copy of `values`.
    !!
    !! @ingroup group_query_where
    function where_array(values, p) result(res)
        class(*), intent(in)            :: values(:)
        type(predicate), intent(in)     :: p
        type(where_query) :: res

        call res%handle%own(array(values))
        res%p = p
    end function

    function where_get_iterator(this) result(it)
        class(where_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        !private
        class(iterable), pointer :: source

        allocate(where_iterator :: it)
        select type (it)
        type is (where_iterator)
            it%query => this
            source => this%handle%get()

            if (associated(source)) then
                it%source_iterator = source%get_iterator()
            end if
        end select
    end function

    logical function where_move_next(this)
        class(where_iterator), target, intent(inout) :: this

        where_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%query)) return
        if (.not. allocated(this%source_iterator)) return
        if (.not. associated(this%query%p%apply)) return

        do while (this%source_iterator%move_next())
            if (this%query%p%apply(this%source_iterator%current)) then
                this%current => this%source_iterator%current
                where_move_next = .true.
                return
            end if
        end do
    end function

    subroutine where_reset(this)
        class(where_iterator), intent(inout) :: this

        nullify(this%current)

        if (allocated(this%source_iterator)) then
            call this%source_iterator%reset()
        end if
    end subroutine

    subroutine where_iterator_finalize(this)
        type(where_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)

        if (allocated(this%source_iterator)) then
            deallocate(this%source_iterator)
        end if
    end subroutine

    subroutine where_finalize(this)
        type(where_query), intent(inout) :: this

        if (associated(this%p%apply)) nullify(this%p%apply)
    end subroutine

end module

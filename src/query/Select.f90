!> @file
!! @defgroup group_query_select Select
!! @ingroup group_query
!! Projects each element of a sequence into a new value.
!!
!! `.select.` applies a `selector` to every element of its source and produces
!! the results, in the source order. The projected values can have a different
!! type than the source elements, which makes `.select.` the natural way to
!! convert, extract, or compute values inside a pipeline.
!!
!! The selector is evaluated lazily, once per element, while the resulting
!! iterator advances, and again on every traversal. Each projected value is
!! owned by the iterator: `current` references it until the iterator advances or
!! is reset, after which the previous value is released. Copy the value if it
!! must be kept longer. If the selector wrapper is not associated with a
!! procedure, the query produces no elements.
!!
!! @section select_examples Examples
!!
!! Squaring values:
!!
!! @code{.f90}
!! query = ([1, 2, 3]) .select. selector(square_integer)
!! ! 1, 4, 9
!! @endcode
!!
!! Changing the element type:
!!
!! @code{.f90}
!! query = (borrow(points)) .select. selector(norm)   ! point -> real(r8)
!! total = 0.0_r8
!! call query%sum(total)
!! @endcode
!!
!! Filtering before projecting:
!!
!! @code{.f90}
!! query = (records) &
!!       .where.  (predicate(is_active)) &
!!       .select. (selector(get_name))
!! names = list_string(query)
!! @endcode
!!
!! with a selector such as:
!!
!! @code{.f90}
!! function square_integer(value) result(res)
!!     class(*), intent(in) :: value
!!     class(*), allocatable :: res
!!     select type (value)
!!     type is (integer)
!!         res = value * value
!!     end select
!! end function
!! @endcode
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

    !> Projects each element of a sequence with a selector.
    !!
    !! Overloads accept:
    !! - an iterable, which the query copies;
    !! - an iterable wrapped by `borrow`, which the query references;
    !! - a native array, which the query copies.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! query = source .select. selector(f)
    !! query = borrow(source) .select. selector(f)
    !! query = ([1, 2, 3]) .select. selector(f)
    !! @endcode
    !!
    !! @ingroup group_query_select
    interface operator(.select.)
        module procedure :: select_iterable
        module procedure :: select_array
        module procedure :: select_borrow_iterable
    end interface

    !> Generic function form of `.select.`.
    !!
    !! Accepts the same arguments as the operator and returns the same query.
    !!
    !! @ingroup group_query_select
    interface select
        module procedure :: select_iterable
        module procedure :: select_array
        module procedure :: select_borrow_iterable
    end interface

contains

    !> Applies `.select.` to an iterable that the query owns.
    !!
    !! The source is copied into the query, which therefore remains valid after
    !! the original goes out of scope. Later changes to the original are not visible
    !! through the query.
    !!
    !! @param[in] source
    !! Source sequence.
    !! @param[in] s
    !! Selector computing the projected value of each element.
    !! @return A lazily evaluated query over a copy of `source`.
    !!
    !! @ingroup group_query_select
    function select_iterable(source, s) result(res)
        class(iterable), intent(in) :: source
        type(selector), intent(in)  :: s
        type(select_query) :: res

        call res%handle%own(source)
        res%s = s
    end function

    !> Applies `.select.` to a borrowed iterable.
    !!
    !! The query references the iterable wrapped by `borrow` instead of copying
    !! it. The original must outlive the query, and changes made to it are visible
    !! the next time the query is traversed.
    !!
    !! @param[in] source
    !! Iterable wrapped by `borrow`.
    !! @param[in] s
    !! Selector computing the projected value of each element.
    !! @return A lazily evaluated query referencing the borrowed iterable.
    !!
    !! @ingroup group_query_select
    function select_borrow_iterable(source, s) result(res)
        class(borrowed_iterable), intent(in)  :: source
        type(selector), intent(in)          :: s
        type(select_query) :: res

        call res%handle%borrow(source%get())
        res%s = s
    end function

    !> Applies `.select.` to a native array.
    !!
    !! The array is copied into an `array` iterable owned by the query.
    !!
    !! @param[in] values
    !! Array providing the source elements, in array order.
    !! @param[in] s
    !! Selector computing the projected value of each element.
    !! @return A lazily evaluated query over a copy of `values`.
    !!
    !! @ingroup group_query_select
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

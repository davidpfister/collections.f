!> @file
!! @defgroup group_query_zip Zip
!! @ingroup group_query
!! Combines two sequences element by element.
!!
!! `.zip.` traverses two sources in lockstep and produces one value for each
!! pair of corresponding elements. The sequence ends as soon as either source
!! is exhausted, so its length is that of the shorter source.
!!
!! By default, each produced value is a `tuple` holding copies of the two
!! elements. A `zip_selector` can be supplied instead to combine each pair into
!! an arbitrary value, for example a sum or a derived type.
!!
!! The two sources are passed as a `tuple`, whose items can be iterables or
!! native arrays. Both sources are always copied into the query; borrowing is
!! not supported. Execution stops with an error if the tuple does not contain
!! exactly two items, if an item is not iterable, or if the selector is not
!! associated with a procedure.
!!
!! Each produced value is owned by the iterator: `current` references it until
!! the iterator advances or is reset.
!!
!! This module is not re-exported by @ref group_query and must be used
!! explicitly.
!!
!! @section zip_examples Examples
!!
!! Pairing two arrays:
!!
!! @code{.f90}
!! use collections_query_zip
!! use collections_tuple
!!
!! query = .zip. tuple([1, 2, 3], [10, 20, 30])
!! ! tuple(1, 10), tuple(2, 20), tuple(3, 30)
!! ...
!! @endcode
!!
!! Reading the pairs:
!!
!! @code{.f90}
!! it = query%get_iterator()
!! do while (it%move_next())
!!     select type (pair => it%current)
!!     type is (tuple)
!!         ! pair%get(1), pair%get(2)
!!     end select
!! end do
!! ...
!! @endcode
!!
!! Combining the pairs with a selector:
!!
!! @code{.f90}
!! query = (tuple(prices, quantities)) .zip. (zip_selector(multiply))
!! call query%sum(total)
!! ...
!! @endcode
!!
!! with a selector such as:
!!
!! @code{.f90}
!! function multiply(first, second) result(value)
!!     class(*), intent(in) :: first, second
!!     class(*), allocatable :: value
!!     select type (first)
!!     type is (real(r8))
!!         select type (second)
!!         type is (integer)
!!             value = first * second
!!         end select
!!     end select
!! end function
!! ...
!! @endcode
module collections_query_zip
    use collections_iterator, only : iterator
    use collections_iterable, only : iterable
    use collections_query_source, only : source_handle
    use collections_tuple, only : tuple

    implicit none; private

    public :: operator(.zip.), zip, zip_selector

    !> Interface of the procedures combining a pair of zipped elements.
    !!
    !! A zip selector receives the corresponding elements of the two sources and
    !! returns the value to produce for that pair. It lets client code decide how
    !! pairs are represented, instead of always producing tuples.
    !!
    !! Implementations are written by users and wrapped with `zip_selector`, or
    !! passed directly to the `zip` function. They typically use `select type` on
    !! both arguments and allocate the result with the desired dynamic type.
    !!
    !! @param[in] first
    !! Element of the first source.
    !! @param[in] second
    !! Corresponding element of the second source.
    !!
    !! @return Value produced for the pair.
    !!
    !! @ingroup group_query_zip
    abstract interface
        function zip_selector_x(first, second) result(value)
            import
            implicit none
            class(*), intent(in) :: first
            class(*), intent(in) :: second
            class(*), allocatable :: value
        end function
    end interface

    !> Wrapper around a procedure combining a pair of zipped elements.
    !!
    !! `zip_selector` turns a procedure conforming to `zip_selector_x` into a value
    !! that can be passed to the `.zip.` operator.
    !!
    !! @section zip_selector_examples Examples
    !!
    !! @code{.f90}
    !! query = (tuple(first, second)) .zip. (zip_selector(add_values))
    !! ...
    !! @endcode
    !!
    !! @section zip_selector_constructors Constructors
    !!
    !! @b Constructor
    !! @code{.f90}
    !! type(zip_selector) function zip_selector(procedure)
    !! ...
    !! @endcode
    !!
    !! Associates the wrapper with `procedure`.
    !!
    !! @ingroup group_query_zip
    type :: zip_selector
        private
        procedure(zip_selector_x), pointer, nopass :: apply => null()
    contains
        !> Determines whether the wrapper is associated with a procedure.
        !! @ingroup group_query_zip
        procedure, pass(this), public :: associated => zip_selector_associated
    end type

    !> Creates a zip selector from a procedure.
    !!
    !! @ingroup group_query_zip
    interface zip_selector
        module procedure :: zip_selector_new
    end interface

    !> Lazily evaluated sequence combining two sources element by element.
    !!
    !! A `zip_query` is created by `.zip.` or `zip` and is normally handled through
    !! the `iterable` interface. It owns copies of its two sources and, optionally,
    !! a selector applied to each pair. Every call to `get_iterator` starts an
    !! independent traversal of both sources.
    !!
    !! @section zip_query_examples Examples
    !!
    !! @code{.f90}
    !! class(iterable), allocatable :: query
    !!
    !! query = .zip. tuple(first, second)
    !! n = query%count()
    !! ...
    !! @endcode
    !!
    !! @ingroup group_query_zip
    type, extends(iterable), public :: zip_query
        private
        type(source_handle) :: first_source
        type(source_handle) :: second_source
        logical             :: has_selector = .false.
        type(zip_selector)  :: selector
    contains
        procedure, pass(this) :: get_iterator => zip_get_iterator
    end type

    !> Iterator over a `zip_query`.
    !!
    !! The iterator advances both source iterators together and exposes the value
    !! built from the current pair through `current`. The value is owned by the
    !! iterator and replaced on each successful call to `move_next`.
    !!
    !! Zip iterators are obtained from `zip_query%get_iterator` rather than
    !! constructed directly.
    !!
    !! @ingroup group_query_zip
    type, extends(iterator), public :: zip_iterator
        private
        class(zip_query), pointer       :: query => null()
        class(iterator), allocatable    :: first_iterator
        class(iterator), allocatable    :: second_iterator
        class(*), allocatable           :: value
    contains
        procedure, pass(this), public :: move_next => zip_move_next
        procedure, pass(this), public :: reset => zip_reset
        final :: zip_finalize
    end type

    !> Combines two sequences element by element.
    !!
    !! Overloads support:
    !! - the unary form, which produces a `tuple` for each pair;
    !! - the binary form, which applies a `zip_selector` to each pair.
    !!
    !! The sources are passed as a two-item `tuple` of iterables or arrays.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! query = .zip. tuple(first, second)
    !! query = (tuple(first, second)) .zip. (zip_selector(f))
    !! ...
    !! @endcode
    !!
    !! @ingroup group_query_zip
    interface operator(.zip.)
        module procedure :: zip_unary
        module procedure :: zip_binary_from_tuple
    end interface

    !> Generic function form of `.zip.`.
    !!
    !! In addition to the operator forms, the function accepts the two sources as
    !! separate iterables together with a selector procedure.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! query = zip(tuple(first, second))
    !! query = zip(tuple(first, second), zip_selector(f))
    !! query = zip(first, second, f)
    !! ...
    !! @endcode
    !!
    !! @ingroup group_query_zip
    interface zip
        module procedure :: zip_unary
        module procedure :: zip_binary
        module procedure :: zip_binary_from_tuple
    end interface

contains

    !> Creates a zip selector associated with a procedure.
    !!
    !! @param[in] procedure
    !! Procedure conforming to `zip_selector_x`.
    !!
    !! @return A selector wrapping `procedure`.
    !!
    !! @ingroup group_query_zip
    function zip_selector_new(procedure) result(selector)
        procedure(zip_selector_x) :: procedure
        type(zip_selector) :: selector

        selector%apply => procedure
    end function

    !> Determines whether a zip selector is associated with a procedure.
    !!
    !! @param[in] this
    !! Selector to inspect.
    !!
    !! @return `.true.` if a procedure has been assigned; `.false.` otherwise.
    !!
    !! @ingroup group_query_zip
    logical function zip_selector_associated(this) result(res)
        use, intrinsic :: iso_c_binding
        class(zip_selector), intent(in) :: this

        !bug in gfortran with `associated`
        res = c_associated(c_funloc(this%apply))
    end function

    !> Zips two sources into a sequence of tuples.
    !!
    !! Each produced element is a `tuple` holding copies of the corresponding
    !! elements of the two sources. Both sources are copied into the query.
    !!
    !! @param[in] sources
    !! Two-item tuple whose items are iterables or arrays.
    !!
    !! @return A lazily evaluated query producing one tuple per pair of elements.
    !!
    !! @ingroup group_query_zip
    function zip_unary(sources) result(query)
        type(tuple), intent(in) :: sources
        type(zip_query) :: query

        if (sources%size() /= 2) then
            error stop 'zip: exactly two sources are required'
        end if

        select type (v => sources%at(1))
        class is (iterable)
            call query%first_source%own(v)
        class default
            error stop 'zip: unsupported type'
        end select

        select type (v => sources%at(2))
        class is (iterable)
            call query%second_source%own(v)
        class default
            error stop 'zip: unsupported type'
        end select
    end function

    !> Zips two iterables and combines each pair with a procedure.
    !!
    !! Both sources are copied into the query.
    !!
    !! @param[in] source1
    !! First source sequence.
    !! @param[in] source2
    !! Second source sequence.
    !! @param[in] f
    !! Procedure conforming to `zip_selector_x`, applied to each pair.
    !!
    !! @return A lazily evaluated query producing `f(a, b)` for each pair of
    !! elements `a` and `b`.
    !!
    !! @ingroup group_query_zip
    function zip_binary(source1, source2, f) result(query)
        class(iterable), intent(in) :: source1
        class(iterable), intent(in) :: source2
        procedure(zip_selector_x) :: f
        type(zip_query) :: query

        call query%first_source%own(source1)
        call query%second_source%own(source2)

        query%selector = zip_selector(f)
        query%has_selector = .true.
    end function

    !> Zips two sources and combines each pair with a selector.
    !!
    !! Both sources are copied into the query.
    !!
    !! @param[in] sources
    !! Two-item tuple whose items are iterables or arrays.
    !! @param[in] selector
    !! Associated selector applied to each pair.
    !!
    !! @return A lazily evaluated query producing one combined value per pair of
    !! elements.
    !!
    !! @ingroup group_query_zip
    function zip_binary_from_tuple(sources, selector) result(query)
        type(tuple), intent(in) :: sources
        type(zip_selector), intent(in) :: selector
        type(zip_query) :: query

        if (sources%size() /= 2) then
            error stop 'zip: exactly two sources are required'
        end if

        if (.not. selector%associated()) then
            error stop 'zip: selector is not associated'
        end if

        select type (v => sources%at(1))
        class is (iterable)
            call query%first_source%own(v)
        class default
            error stop 'zip: unsupported type'
        end select

        select type (v => sources%at(2))
        class is (iterable)
            call query%second_source%own(v)
        class default
            error stop 'zip: unsupported type'
        end select

        query%selector = selector
        query%has_selector = .true.
    end function

    !> Creates an iterator over a zip query.
    !!
    !! Each call starts an independent traversal of both sources.
    !!
    !! @param[in] this
    !! Zip query to traverse.
    !!
    !! @return A new iterator positioned before the first pair.
    !!
    !! @ingroup group_query_zip
    function zip_get_iterator(this) result(it)
        class(zip_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        !private
        class(iterable), pointer :: source

        allocate(zip_iterator :: it)

        select type (it)
        type is (zip_iterator)
            it%query => this
            source => this%first_source%get()

            if (associated(source)) then
                it%first_iterator = source%get_iterator()
            end if

            source => this%second_source%get()

            if (associated(source)) then
                it%second_iterator = source%get_iterator()
            end if
            nullify(it%current)
        end select
    end function

    logical function zip_move_next(this)
        class(zip_iterator), target, intent(inout) :: this
        !private
        class(*), pointer :: first
        class(*), pointer :: second

        nullify(this%current)

        if (.not. this%first_iterator%move_next()) then
            zip_move_next = .false.
            return
        end if

        if (.not. this%second_iterator%move_next()) then
            zip_move_next = .false.
            return
        end if

        first => this%first_iterator%current
        second => this%second_iterator%current

        if (this%query%has_selector) then
            this%value = this%query%selector%apply(first, second)
        else
            this%value = tuple(first, second)
        end if
        this%current => this%value
        zip_move_next = .true.
    end function

    subroutine zip_reset(this)
        class(zip_iterator), intent(inout) :: this

        call this%first_iterator%reset()
        call this%second_iterator%reset()

        if (allocated(this%value)) then
            deallocate(this%value)
        end if

        nullify(this%current)
    end subroutine

    subroutine zip_finalize(this)
        type(zip_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)
    end subroutine

end module

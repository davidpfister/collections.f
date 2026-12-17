!> @file
!! @defgroup group_array Array
!! Provides iterable views over Fortran arrays and scalar values.
!!
!! The `collections_array` module adapts ordinary Fortran values and arrays
!! to the `iterable` abstraction used by the collections and query APIs.
!!
!! The module provides:
!! - construction of an iterable from a single scalar value;
!! - construction of an iterable from an array of arbitrary type;
!! - sequential iteration over the resulting values;
!! - independent iterators that can be reset and traversed repeatedly.
!!
!! The resulting iterable owns a copy of the supplied values. Changes made
!! to the original scalar or array after construction therefore do not affect
!! the iterable.
!!
!! The module is primarily used as the bridge between native Fortran arrays
!! and the query infrastructure. An `array` can consequently be used wherever
!! an `iterable` is accepted.
!!
!! @section array_examples Examples
!!
!! A scalar can be converted into a one-element iterable:
!!
!! @code{.f90}
!! class(iterable), allocatable :: values
!!
!! values = array(42)
!! ...
!! @endcode
!!
!! An array can be converted directly:
!!
!! @code{.f90}
!! integer :: values(3) = [10, 20, 30]
!! class(iterable), allocatable :: source
!!
!! source = array(values)
!! ...
!! @endcode
!!
!! The resulting iterable can be consumed by the query API:
!!
!! @code{.f90}
!! class(iterable), allocatable :: source
!!
!! source = array([1, 2, 3, 4, 5])
!! query = source .where. predicate(is_even)
!! ...
!! @endcode
!!
!! An iterable can also be traversed directly through its iterator:
!!
!! @code{.f90}
!! class(iterable), allocatable :: source
!! class(iterator), allocatable :: it
!!
!! source = array([10, 20, 30])
!! it = source%get_iterator()
!!
!! do while (it%move_next())
!!     select type (value => it%current)
!!     type is (integer)
!!         ! Process value.
!!     end select
!! end do
!! ...
!! @endcode
module collections_array
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_common, only: ssize

    implicit none; private

    public :: array, array_iterable

#ifdef __GFORTRAN__
    type :: string
        character(:), allocatable :: chars
    end type
#endif

    !> Iterable representation of a Fortran array.
    !!
    !! `array_iterable` provides the `iterable` abstraction for a sequence of
    !! values stored in array order. It owns its values and creates independent
    !! iterators for traversing them.
    !!
    !! The type is normally created through the `array` constructor rather than
    !! instantiated directly.
    !!
    !! @section array_iterable_examples Examples
    !!
    !! @code{.f90}
    !! class(iterable), allocatable :: source
    !!
    !! source = array([1, 2, 3])
    !! ...
    !! @endcode
    !!
    !! @ingroup group_array
    type, extends(iterable) :: array_iterable
        private
        class(*), allocatable :: values(:)
    contains
        procedure, pass(this), public :: get_iterator => array_get_iterator
    end type

    type, extends(iterator) :: array_iterator
        private
        class(array_iterable), pointer :: source => null()
        integer :: index = 0
    contains
        procedure, pass(this), public :: move_next => array_iterator_move_next
        procedure, pass(this), public :: reset => array_iterator_reset
    end type

    !> Constructs an iterable from a scalar value or an array.
    !!
    !! The constructor accepts either a single polymorphic scalar or an array.
    !! In both cases, the supplied values are copied into an independent iterable
    !! sequence.
    !!
    !! The scalar form creates a sequence containing exactly one element.
    !! The array form preserves the array element order.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! source = array(value)
    !! source = array(values)
    !! ...
    !! @endcode
    !!
    !! @ingroup group_array
    interface array
        module procedure :: array_create_from_scalar
        module procedure :: array_create_from_array
    end interface

contains

    !> Creates an iterable containing a single value.
    !!
    !! The supplied value is copied into a one-element sequence. The returned
    !! iterable owns that copy independently of the original value.
    !!
    !! @param[in] value
    !! Value to place in the resulting sequence.
    !!
    !! @return An iterable containing exactly one element.
    !!
    !! @ingroup group_array
    function array_create_from_scalar(value) result(res)
        class(*), intent(in) :: value
        class(iterable), allocatable :: res
        !private
        class(*), allocatable :: tmp(:)

        allocate(tmp(1), source=value)
        allocate(res, source=array_create_from_array(tmp))
    end function

    !> Creates an iterable from an array of values.
    !!
    !! The resulting iterable contains a copy of the supplied array and
    !! enumerates its elements in array order. The input array may contain values
    !! of any supported Fortran type.
    !!
    !! Character arrays are represented internally in a form that allows them to
    !! participate in the polymorphic iterable interface.
    !!
    !! @param[in] values
    !! Array whose elements are copied into the resulting iterable.
    !!
    !! @return An iterable containing the values in the same order as `values`.
    !!
    !! @ingroup group_array
    function array_create_from_array(values) result(res)
        class(*), intent(in) :: values(:)

#ifdef __GFORTRAN__
        class(iterable), allocatable :: res
        !private
        integer :: i
        type(string), allocatable :: str(:)

        allocate(array_iterable :: res)
        select type (res)
        type is (array_iterable)
            select type (values)
            type is (character(*))
                allocate(str(size(values)))
                do i = 1, size(values)
                    str(i) = string(values(i))
                end do
                allocate(res%values, source=str)
            class default
                allocate(res%values(size(values)), source=values(:))
            end select
        end select
#else
        type(array_iterable) :: res

        allocate(res%values(size(values)), source=values)
#endif
    end function

    !> Creates an iterator for an array iterable.
    !!
    !! Each call creates a new iterator positioned before the first element.
    !! Multiple iterators created from the same iterable can therefore be
    !! traversed independently.
    !!
    !! @param[in] this
    !! Array iterable to traverse.
    !!
    !! @return A new iterator positioned before the first element.
    !!
    !! @ingroup group_array
    function array_get_iterator(this) result(it)
        class(array_iterable), target, intent(in) :: this
        class(iterator), allocatable :: it
        !private
        type(array_iterator), allocatable :: tmp

        allocate(array_iterator :: it)
        select type (it)
        type is (array_iterator)
            it%source => this
            it%index = 0
        end select
    end function

    logical function array_iterator_move_next(this)
        class(array_iterator), target, intent(inout) :: this

        array_iterator_move_next = .false.
        nullify(this%current)

        if (.not. associated(this%source)) return
        if (this%index >= ssize(this%source%values)) return
        this%index = this%index + 1
        select type (v => this%source%values(this%index))
#ifdef __GFORTRAN__
        type is (string)
            this%current => v%chars
#endif
        class default
            this%current => v
        end select
        array_iterator_move_next = .true.
    end function

    subroutine array_iterator_reset(this)
        class(array_iterator), intent(inout) :: this

        this%index = 0
        nullify(this%current)
    end subroutine
end module

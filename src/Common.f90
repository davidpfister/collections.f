!> @file
!! @defgroup group_common Common Utilities
!! Provides callback wrappers and utilities shared by the collections library.
!!
!! The `collections_common` module defines the callback abstractions used by
!! query operators and other components that need to invoke user-supplied
!! procedures. It also provides a size helper that supports assumed-rank
!! arguments.
!!
!! Features:
!! - Predicate callbacks that test individual values.
!! - Reducer callbacks that combine two values into a result.
!! - Selector callbacks that transform a value into a result.
!! - Constructor interfaces that associate callback wrappers with procedures.
!! - Association checks for determining whether a callback is available.
!! - A size helper that returns zero when its optional argument is absent.
!!
!! The callback wrappers separate the procedure interfaces expected by the
!! library from the procedures supplied by callers. They can be passed as
!! ordinary derived-type values to query operators and other APIs.
!!
!! A predicate returns a logical value. A reducer accepts two values and
!! returns an allocatable polymorphic result. A selector accepts one value
!! and returns an allocatable polymorphic result. These interfaces allow
!! callbacks to operate on values without requiring a specific declared type
!! in the callback signature.
!!
!! The arguments are unlimited polymorphic because the library traverses
!! sequences whose element type is only known at run time. A callback
!! therefore uses `select type` to recover the concrete type it expects, and
!! decides how to handle any other type.
!!
!! @section common_examples Examples
!!
!! A predicate can be passed to the `predicate` constructor:
!!
!! @code{.f90}
!! type(predicate) :: test
!!
!! test = predicate(is_positive)
!! @endcode
!!
!! where the callback has the following form:
!!
!! @code{.f90}
!! logical function is_positive(value)
!!     class(*), intent(in) :: value
!!
!!     is_positive = .false.
!!     select type (value)
!!     type is (integer)
!!         is_positive = value > 0
!!     end select
!! end function
!! @endcode
!!
!! A selector can transform a value into a different type:
!!
!! @code{.f90}
!! type(selector) :: transform
!!
!! transform = selector(to_double)
!! @endcode
!!
!! A reducer combines two values into one result:
!!
!! @code{.f90}
!! type(reducer) :: combine
!!
!! combine = reducer(add_values)
!! @endcode
!!
!! The association checks can be used before invoking a callback:
!!
!! @code{.f90}
!! if (test%associated()) then
!!     ! Invoke the predicate through the wrapper.
!! end if
!! @endcode
!!
!! The `ssize` helper returns the size of an array, or zero when its optional
!! argument is omitted:
!!
!! @code{.f90}
!! integer :: n
!! integer :: values(3) = [10, 20, 30]
!!
!! n = ssize(values) ! Returns 3.
!! n = ssize()       ! Returns 0.
!! @endcode
module collections_common
    implicit none; private

    public :: ssize, function_predicate, predicate, &
            function_reducer, reducer, &
            function_selector, selector

    !> Abstract interface for a predicate callback.
    !!
    !! A predicate examines one value and returns a logical result. Callers
    !! provide procedures matching this interface and wrap them in a
    !! `predicate` value before passing them to APIs that accept predicates.
    !!
    !! @param[in] value
    !! Value to examine. The callback determines its concrete type when needed.
    !!
    !! @return `.true.` when the value satisfies the predicate; `.false.` otherwise.
    !!
    !! @ingroup group_common
    abstract interface
        logical function function_predicate(value)
            implicit none
            class(*), intent(in) :: value
        end function
    end interface

    !> Wrapper for a predicate callback.
    !!
    !! A `predicate` stores a procedure pointer conforming to
    !! `function_predicate`. It allows APIs to accept a predicate as a derived-type
    !! argument and provides an `associated` method to check whether a callback
    !! has been assigned.
    !!
    !! Construct instances with the `predicate` constructor. A default-initialized
    !! instance has no associated callback.
    !!
    !! The wrapped procedure is invoked through the public `apply` procedure
    !! pointer component. Invoking `apply` on a wrapper without an associated
    !! callback is invalid, so check `associated()` first when the wrapper may
    !! be empty.
    !!
    !! @section predicate_examples Examples
    !!
    !! @code{.f90}
    !! type(predicate) :: test
    !!
    !! test = predicate(is_positive)
    !! if (test%associated()) then
    !!     ! The callback is available.
    !! end if
    !! @endcode
    !!
    !! @section predicate_constructors Constructors
    !!
    !! @b Constructor
    !! @code{.f90}
    !! type(predicate) function predicate(proc)
    !! @endcode
    !!
    !! Associates the wrapper with the supplied procedure.
    !!
    !! @param[in] proc
    !! Procedure conforming to `function_predicate`.
    !!
    !! @return A predicate wrapper associated with `proc`.
    !!
    !! @ingroup group_common
    type :: predicate
        procedure(function_predicate), pointer, nopass :: apply => null()
    contains
        procedure, pass(this), public :: associated => predicate_associated
        final :: predicate_finalize
    end type

    !> Creates a predicate wrapper for a procedure.
    !!
    !! Associates the returned wrapper with the supplied predicate callback.
    !!
    !! @param[in] proc
    !! Procedure conforming to `function_predicate`.
    !!
    !! @return A predicate wrapper associated with `proc`.
    !!
    !! @ingroup group_common
    interface predicate
        module procedure :: predicate_new
    end interface

    !> Abstract interface for a reducer callback.
    !!
    !! A reducer combines two values into a single result. The result is
    !! allocatable and polymorphic, allowing the callback to return a value whose
    !! dynamic type is selected by the implementation.
    !!
    !! Callers provide procedures matching this interface and wrap them in a
    !! `reducer` value.
    !!
    !! @param[in] first
    !! First value supplied to the reducer.
    !!
    !! @param[in] second
    !! Second value supplied to the reducer.
    !!
    !! @return An allocated polymorphic result containing the combined value.
    !!
    !! @ingroup group_common
    abstract interface
        function function_reducer(first, second) result(value)
            import
            implicit none
            class(*), intent(in) :: first
            class(*), intent(in) :: second
            class(*), allocatable :: value
        end function
    end interface

    !> Wrapper for a reducer callback.
    !!
    !! A `reducer` stores a procedure pointer conforming to
    !! `function_reducer`. It allows APIs to accept a combining operation as a
    !! derived-type argument and provides an `associated` method to check whether
    !! a callback has been assigned.
    !!
    !! Construct instances with the `reducer` constructor. A default-initialized
    !! instance has no associated callback.
    !!
    !! The wrapped procedure is invoked through the public `apply` procedure
    !! pointer component. Invoking `apply` on a wrapper without an associated
    !! callback is invalid, so check `associated()` first when the wrapper may
    !! be empty.
    !!
    !! @section reducer_examples Examples
    !!
    !! @code{.f90}
    !! type(reducer) :: combine
    !!
    !! combine = reducer(add_values)
    !! if (combine%associated()) then
    !!     ! The callback is available.
    !! end if
    !! @endcode
    !!
    !! @section reducer_constructors Constructors
    !!
    !! @b Constructor
    !! @code{.f90}
    !! type(reducer) function reducer(p)
    !! @endcode
    !!
    !! Associates the wrapper with the supplied procedure.
    !!
    !! @param[in] p
    !! Procedure conforming to `function_reducer`.
    !!
    !! @return A reducer wrapper associated with `p`.
    !!
    !! @ingroup group_common
    type :: reducer
        procedure(function_reducer), pointer, nopass :: apply => null()
    contains
        procedure, pass(this), public :: associated => reducer_associated
        final :: reducer_finalize
    end type

    !> Creates a reducer wrapper for a procedure.
    !!
    !! Associates the returned wrapper with the supplied reducer callback.
    !!
    !! @param[in] p
    !! Procedure conforming to `function_reducer`.
    !!
    !! @return A reducer wrapper associated with `p`.
    !!
    !! @ingroup group_common
    interface reducer
        module procedure reducer_new
    end interface

    !> Abstract interface for a selector callback.
    !!
    !! A selector transforms one input value into a result. The result is
    !! allocatable and polymorphic, allowing the selected value to have a
    !! different dynamic type from the input.
    !!
    !! Callers provide procedures matching this interface and wrap them in a
    !! `selector` value.
    !!
    !! @param[in] value
    !! Value to transform.
    !!
    !! @return An allocated polymorphic result containing the selected value.
    !!
    !! @ingroup group_common
    abstract interface
        function function_selector(value) result(res)
            implicit none
            class(*), intent(in) :: value
            class(*), allocatable :: res
        end function
    end interface

    !> Wrapper for a selector callback.
    !!
    !! A `selector` stores a procedure pointer conforming to
    !! `function_selector`. It allows APIs to accept a transformation as a
    !! derived-type argument and provides an `associated` method to check whether
    !! a callback has been assigned.
    !!
    !! Construct instances with the `selector` constructor. A default-initialized
    !! instance has no associated callback.
    !!
    !! The wrapped procedure is invoked through the public `apply` procedure
    !! pointer component. Invoking `apply` on a wrapper without an associated
    !! callback is invalid, so check `associated()` first when the wrapper may
    !! be empty.
    !!
    !! @section selector_examples Examples
    !!
    !! @code{.f90}
    !! type(selector) :: transform
    !!
    !! transform = selector(to_double)
    !! if (transform%associated()) then
    !!     ! The callback is available.
    !! end if
    !! @endcode
    !!
    !! @section selector_constructors Constructors
    !!
    !! @b Constructor
    !! @code{.f90}
    !! type(selector) function selector(proc)
    !! @endcode
    !!
    !! Associates the wrapper with the supplied procedure.
    !!
    !! @param[in] proc
    !! Procedure conforming to `function_selector`.
    !!
    !! @return A selector wrapper associated with `proc`.
    !!
    !! @ingroup group_common
    type :: selector
        procedure(function_selector), pointer, nopass :: apply => null()
    contains
        procedure, pass(this), public :: associated => selector_associated
        final :: selector_finalize
    end type

    !> Creates a selector wrapper for a procedure.
    !!
    !! Associates the returned wrapper with the supplied selector callback.
    !!
    !! @param[in] proc
    !! Procedure conforming to `function_selector`.
    !!
    !! @return A selector wrapper associated with `proc`.
    !!
    !! @ingroup group_common
    interface selector
        module procedure :: selector_new
    end interface

contains

    !> Returns the size of an array, or zero when no array is supplied.
    !!
    !! The assumed-rank argument allows the helper to accept arrays of different
    !! ranks. The argument is optional, so callers can use `ssize()` to obtain
    !! zero without declaring a separate empty array.
    !!
    !! @param[in] x
    !! Optional array whose number of elements is returned.
    !!
    !! @return The number of elements in `x`, or zero if `x` is absent.
    !!
    !! @ingroup group_common
    pure integer function ssize(x) result(res)
        class(*), dimension(..), intent(in), optional :: x
        res = 0
        if (present(x)) res = size(x)
    end function

    function predicate_new(proc) result(res)
        procedure(function_predicate) :: proc
        type(predicate) :: res

        res%apply => proc
    end function

    !> Reports whether a predicate callback is associated.
    !!
    !! Returns `.true.` when the wrapper has an associated callback and
    !! `.false.` otherwise.
    !!
    !! @param[in] this
    !! Predicate wrapper to inspect.
    !!
    !! @return `.true.` if the callback is associated; `.false.` otherwise.
    !!
    !! @ingroup group_common
    logical function predicate_associated(this) result(res)
        use, intrinsic :: iso_c_binding
        class(predicate), intent(in) :: this

        !bug in gfortran with `associated`
        res = c_associated(c_funloc(this%apply))
    end function

    !> Clears a predicate wrapper's procedure pointer when it is finalized.
    !!
    !! @private
    subroutine predicate_finalize(this)
        type(predicate), intent(inout) :: this

#ifndef __GFORTRAN__
        nullify(this%apply)
#endif
    end subroutine

    function reducer_new(p) result(res)
        procedure(function_reducer)   :: p
        type(reducer) :: res

        res%apply => p
    end function

    !> Reports whether a reducer callback is associated.
    !!
    !! Returns `.true.` when the wrapper has an associated callback and
    !! `.false.` otherwise.
    !!
    !! @param[in] this
    !! Reducer wrapper to inspect.
    !!
    !! @return `.true.` if the callback is associated; `.false.` otherwise.
    !!
    !! @ingroup group_common
    logical function reducer_associated(this) result(res)
        use, intrinsic :: iso_c_binding
        class(reducer), intent(in) :: this

        !bug in gfortran with `associated`
        res = c_associated(c_funloc(this%apply))
    end function

    !> Clears a reducer wrapper's procedure pointer when it is finalized.
    !!
    !! @private
    subroutine reducer_finalize(this)
        type(reducer), intent(inout) :: this

#ifndef __GFORTRAN__
        nullify(this%apply)
#endif
    end subroutine

    function selector_new(proc) result(res)
        procedure(function_selector) :: proc
        type(selector) :: res

#ifndef __GFORTRAN__
        nullify(this%apply)
#endif
    end function

    !> Reports whether a selector callback is associated.
    !!
    !! Returns `.true.` when the wrapper has an associated callback and
    !! `.false.` otherwise.
    !!
    !! @param[in] this
    !! Selector wrapper to inspect.
    !!
    !! @return `.true.` if the callback is associated; `.false.` otherwise.
    !!
    !! @ingroup group_common
    logical function selector_associated(this) result(res)
        use, intrinsic :: iso_c_binding
        class(selector), intent(in) :: this

        !bug in gfortran with `associated`
        res = c_associated(c_funloc(this%apply))
    end function

    !> Clears a selector wrapper's procedure pointer when it is finalized.
    !!
    !! @private
    subroutine selector_finalize(this)
        type(selector), intent(inout) :: this
#ifndef __GFORTRAN__
        nullify(this%apply)
#endif
    end subroutine
end module

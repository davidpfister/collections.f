!> @file
!! @defgroup group_equatable Equatable
!! Provides a common equality abstraction for intrinsic and user-defined values.
!!
!! The `collections_equatable` module defines the `equatable` abstract type
!! and the `.equals.` operator used throughout the collections library to
!! compare values through a common polymorphic interface.
!!
!! The module supports equality comparison between:
!! - objects derived from `equatable`;
!! - character values;
!! - logical values;
!! - integer values of the supported kinds;
!! - real values of the supported kinds;
!! - complex values of the supported kinds;
!! - other values through their storage representation.
!!
!! Values of different dynamic types are never considered equal, so `1` and
!! `1.0`, or `1_int32` and `1_int64`, are different values. For values derived
!! from `equatable`, comparison is delegated to the type's deferred `equals`
!! procedure, allowing each type to define its own equality semantics.
!! Intrinsic values follow the intrinsic Fortran comparison: character values
!! are compared after blank-padding the shorter one, so trailing blanks are not
!! significant, and a real NaN is not equal to itself.
!!
!! The `.equals.` operator is also available for intrinsic values. The module
!! additionally provides the standard `==` and `/=` operators for objects
!! implementing `equatable`.
!!
!! @section equatable_examples Examples
!!
!! Intrinsic values can be compared using `.equals.`:
!!
!! @code{.f90}
!! if (42 .equals. 42) then
!!     ! Values are equal.
!! end if
!!
!! if (.true. .equals. .false.) then
!!     ! Not reached.
!! end if
!! ...
!! @endcode
!!
!! The operator can compare character values as well:
!!
!! @code{.f90}
!! if ('hello' .equals. 'hello') then
!!     ! Values are equal.
!! end if
!! ...
!! @endcode
!!
!! A user-defined type can implement `equatable` and define its own equality
!! semantics:
!!
!! @code{.f90}
!! type, extends(equatable) :: point
!!     integer :: x
!!     integer :: y
!! contains
!!     procedure :: equals => point_equals
!! end type
!! ...
!! @endcode
!!
!! Instances of such a type can then use the common equality operators:
!!
!! @code{.f90}
!! type(point) :: first, second
!!
!! if (first .equals. second) then
!!     ! Points are equal according to point_equals.
!! end if
!!
!! if (first == second) then
!!     ! Equivalent equality test.
!! end if
!!
!! if (first /= second) then
!!     ! Logical negation of equality.
!! end if
!! ...
!! @endcode
module collections_equatable
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => &
            real128

    implicit none; private

    public :: operator(.equals.)

    !> Abstract base type for values that define equality semantics.
    !!
    !! Types extending `equatable` must implement the deferred `equals`
    !! procedure. This procedure determines when two instances of the
    !! derived type represent equal values.
    !!
    !! The type also provides standard Fortran `==` and `/=` operators.
    !! The `==` operator delegates to `equals`, while `/=` represents the
    !! logical negation of equality.
    !!
    !! The type is intended as the common equality contract for objects used
    !! by collections that need to compare polymorphic values, such as sets
    !! and distinct-value queries.
    !!
    !! @section equatable_type_examples Examples
    !!
    !! A derived type implements the equality contract by overriding
    !! `equals`:
    !!
    !! @code{.f90}
    !! type, extends(equatable) :: point
    !!     integer :: x
    !!     integer :: y
    !! contains
    !!     procedure :: equals => point_equals
    !! end type
    !! ...
    !! @endcode
    !!
    !! The resulting objects support all three equality forms:
    !!
    !! @code{.f90}
    !! if (first .equals. second) then
    !!     ...
    !! end if
    !!
    !! if (first == second) then
    !!     ...
    !! end if
    !!
    !! if (first /= second) then
    !!     ...
    !! end if
    !! ...
    !! @endcode
    !!
    !! @ingroup group_equatable
    type, abstract, public :: equatable
    contains
        procedure(equatable_equal_x), deferred, public :: equals
        procedure, pass(lhs), private :: equatable_neq_equatable
        generic :: operator(.equals.) => equals
        generic :: operator(==) => equals
        generic :: operator(/=) => equatable_neq_equatable
    end type

    !> Determines whether two equatable values are equal.
    !!
    !! Every type extending `equatable` implements this deferred procedure. It
    !! is the single place where a type defines its notion of equality; the
    !! `==`, `/=` and `.equals.` operators, as well as collections such as
    !! sets, maps and `.distinct.` queries, all rely on it.
    !!
    !! The right-hand operand is declared as `class(equatable)`, so an
    !! implementation typically uses `select type` and returns `.false.` when
    !! `rhs` is not of a compatible type. Implementations should define an
    !! equivalence relation (reflexive, symmetric and transitive).
    !!
    !! @param[in] lhs
    !! Left-hand value.
    !!
    !! @param[in] rhs
    !! Right-hand value.
    !!
    !! @return `.true.` when the values are equal; `.false.` otherwise.
    !!
    !! @ingroup group_equatable
    abstract interface
        logical function equatable_equal_x(lhs, rhs)
            import
            implicit none
            class(equatable), intent(in) :: lhs
            class(equatable), intent(in) :: rhs
        end function
    end interface

    !> Compares two values of any type for equality.
    !!
    !! The operator accepts intrinsic values, `equatable` values, and values of
    !! any other type. It first requires both operands to have the same dynamic
    !! type, then applies the `equals` procedure of `equatable` values, the
    !! intrinsic comparison for intrinsic values, or a byte-wise comparison of
    !! the storage representation for other types.
    !!
    !! It is the comparison used by the library wherever elements of unknown
    !! type must be compared, for example by `iterable%includes` and
    !! `.distinct.`.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! if (a .equals. b) ...
    !! ...
    !! @endcode
    !!
    !! @ingroup group_equatable
    interface operator(.equals.)
        module procedure :: valequal
    end interface

contains

    !> Compares two equatable values for inequality.
    !!
    !! Implements the `/=` operator of `equatable` as the logical negation of
    !! `equals`, so that it stays consistent with the equality semantics
    !! supplied by the derived type.
    !!
    !! @private
    logical function equatable_neq_equatable(lhs, rhs) result(nequal)
        class(equatable), intent(in) :: lhs
        class(equatable), intent(in) :: rhs

        nequal = .not. lhs%equals(rhs)
    end function

    !> Compares two polymorphic values for equality.
    !!
    !! The comparison first requires both operands to have the same dynamic
    !! type. For values implementing `equatable`, their `equals` procedure
    !! determines the result. Intrinsic character, logical, integer, real,
    !! and complex values use their corresponding intrinsic equality
    !! semantics.
    !!
    !! Values of other types are compared through their storage
    !! representation. This provides equality support for values that do not
    !! implement `equatable`, but it is only meaningful for types without
    !! padding, allocatable or pointer components.
    !!
    !! @param[in] this
    !! First value to compare.
    !!
    !! @param[in] that
    !! Second value to compare.
    !!
    !! @return `.true.` when the operands represent equal values according to
    !! the applicable equality semantics; `.false.` otherwise.
    !!
    !! @ingroup group_equatable
    logical recursive function valequal(this, that) result(equal)
        class(*), intent(in) :: this
        class(*), intent(in) :: that
        !private
        integer(i1), allocatable :: mold(:)

        equal = .false.
        if (.not. same_type_as(this, that)) return

        select type (this)
        class is (equatable)
            select type (that)
            class is (equatable)
                equal = this%equals(that)
            end select
        type is (character(*))
            select type (that)
            type is (character(*))
                equal = this == that
            end select
        type is (logical)
            select type (that)
            type is (logical)
                equal = this .eqv. that
            end select
        type is (integer(i1))
            select type (that)
            type is (integer(i1))
                equal = this == that
            end select
        type is (integer(i2))
            select type (that)
            type is (integer(i2))
                equal = this == that
            end select
        type is (integer(i4))
            select type (that)
            type is (integer(i4))
                equal = this == that
            end select
        type is (integer(i8))
            select type (that)
            type is (integer(i8))
                equal = this == that
            end select
        type is (real(r4))
            select type (that)
            type is (real(r4))
                equal = this == that
            end select
        type is (real(r8))
            select type (that)
            type is (real(r8))
                equal = this == that
            end select
#ifdef _R16
        type is (real(r16))
            select type (that)
            type is (real(r16))
                equal = this == that
            end select
#endif
        type is (complex(r4))
            select type (that)
            type is (complex(r4))
                equal = this == that
            end select
        type is (complex(r8))
            select type (that)
            type is (complex(r8))
                equal = this == that
            end select
#ifdef _R16
        type is (complex(r16))
            select type (that)
            type is (complex(r16))
                equal = this == that
            end select
#endif
        class default
            allocate(mold(storage_size(this) / 8))
            equal = all(transfer(this, mold) == transfer(that, mold))
        end select
    end function
end module

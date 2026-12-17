!> @file
!! @defgroup group_tuple Tuple
!! Fixed-size heterogeneous tuples with two to eight elements.
!!
!! The `collections_tuple` module provides a heterogeneous tuple type whose
!! elements may have different intrinsic or derived types. Each element is
!! stored independently and can be retrieved either as an allocated value or
!! as a pointer to the tuple's stored value.
!!
!! A tuple contains between two and eight elements. The generic `tuple`
!! constructor provides overloads for each supported tuple size. Constructor
!! arguments may be scalar values or rank-one arrays; rank-one arrays are
!! stored as iterables created with `array` (see @ref group_array), which is
!! what allows tuples to carry the sources of a zip query.
!!
!! Tuples extend `object`, so they provide string conversion, hashing, and
!! equality through the common object and equatable abstractions.
!!
!! Features:
!! - Heterogeneous tuples containing two to eight elements.
!! - Scalar and rank-one array constructor arguments.
!! - Value-based element access through `get`.
!! - Pointer-based element access through `at`.
!! - Equality based on element-wise `.equals.` comparison.
!! - String representation using element-wise `.tostring.` conversion.
!! - Hashing based on the ordered sequence of element hashes.
!!
!! @section tuple_examples Examples
!!
!! Constructing a tuple and retrieving an element:
!!
!! @code{.f90}
!! use collections_tuple, only : tuple
!!
!! type(tuple) :: t
!! class(*), allocatable :: value
!!
!! t = tuple(42, 'answer', 3.14)
!! value = t%get(2)
!! ...
!! @endcode
!!
!! The element returned by `get` is an independent allocated value. The
!! `at` method instead provides pointer access to the value stored in the
!! tuple:
!!
!! @code{.f90}
!! use collections_tuple, only : tuple
!!
!! type(tuple) :: t
!! class(*), pointer :: value
!!
!! t = tuple(10, 20, 30)
!! value => t%at(2)
!! ...
!! @endcode
!!
!! A tuple can also contain rank-one arrays. Such arguments are represented
!! as `collections_array` values inside the tuple:
!!
!! @code{.f90}
!! use collections_tuple, only : tuple
!!
!! integer :: values(3) = [10, 20, 30]
!! type(tuple) :: t
!!
!! t = tuple('numbers', values)
!! ...
!! @endcode
!!
!! Tuples compare their elements in order:
!!
!! @code{.f90}
!! use collections_tuple, only : tuple
!!
!! type(tuple) :: left, right
!!
!! left  = tuple(1, 'two', 3)
!! right = tuple(1, 'two', 3)
!!
!! if (left .equals. right) then
!!     print *, 'tuples are equal'
!! end if
!! ...
!! @endcode
!!
!! The tuple also provides string and hash operations through the object
!! abstraction:
!!
!! @code{.f90}
!! use collections_tuple, only : tuple
!! use collections_object, only : tostring, hash
!!
!! type(tuple) :: t
!!
!! t = tuple(1, 'two', 3.0)
!! print *, tostring(t)
!! print *, hash(t)
!! ...
!! @endcode
module collections_tuple
    use, intrinsic :: iso_fortran_env, only : i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 &
            => real128
    use collections_object, only : object, fnv1a, to_bytes, operator(.tostring.), operator(.hash.)
    use collections_equatable, only: equatable, operator(.equals.)
    use collections_array, only: array

    implicit none; private

    public :: tuple, size

    integer(i8), parameter :: FNV_OFFSET = int(z'CBF29CE484222325', i8)
    integer(i8), parameter :: FNV_PRIME = int(z'100000001B3', i8)

    !> A fixed-size heterogeneous tuple containing between two and eight elements.
    !!
    !! Each tuple element is stored as a polymorphic value, allowing the
    !! elements to have different types. Tuple elements retain their
    !! individual types and are compared using the `.equals.` abstraction.
    !!
    !! The tuple extends `object`, so it participates in the common object
    !! protocol for string conversion and hashing.
    !!
    !! Element access is available in two forms. `get` returns an allocated
    !! copy of the selected element, while `at` returns a pointer associated
    !! with the element stored inside the tuple.
    !!
    !! @section tuple_type_examples Type examples
    !!
    !! A tuple can contain heterogeneous scalar values:
    !!
    !! @code{.f90}
    !! type(tuple) :: t
    !!
    !! t = tuple(42, 'hello', 3.14)
    !! ...
    !! @endcode
    !!
    !! A tuple can also contain a rank-one array. The array is stored as an
    !! `array` value rather than as a raw Fortran array:
    !!
    !! @code{.f90}
    !! integer :: values(3) = [1, 2, 3]
    !! type(tuple) :: t
    !!
    !! t = tuple('values', values)
    !! ...
    !! @endcode
    !!
    !! @section tuple_constructors Constructors
    !!
    !! @b Constructor
    !! @code{.f90}
    !! type(tuple) function tuple(a, b [, c, d, e, f, g, h])
    !! ...
    !! @endcode
    !!
    !! The generic `tuple` constructor provides one overload for each size,
    !! from two to eight arguments. Each argument becomes one element, in
    !! argument order, and is copied into the tuple.
    !!
    !! Each argument may be a scalar or a rank-one array. Scalar arguments
    !! are stored with their original dynamic type. Rank-one array arguments
    !! are converted to an `array` iterable before being stored. Arguments of
    !! higher rank are not supported.
    !!
    !! @code{.f90}
    !! t = tuple(1, 2.0)                    ! two elements
    !! t = tuple('id', 42, .true., [1, 2])  ! four elements, the last one iterable
    !! ...
    !! @endcode
    !!
    !! @ingroup group_tuple
    type, extends(object) :: tuple
        private
        class(*), allocatable   :: item1
        class(*), allocatable   :: item2
        class(*), allocatable   :: item3
        class(*), allocatable   :: item4
        class(*), allocatable   :: item5
        class(*), allocatable   :: item6
        class(*), allocatable   :: item7
        class(*), allocatable   :: item8
        integer                 :: count = 0
    contains
        procedure, pass(this), public :: get => tuple_get
        procedure, pass(this), public :: at => tuple_at
        procedure, pass(this), public :: size => tuple_size
        procedure, pass(this), public :: to_string => tuple_to_string
        procedure, pass(this), public :: get_hash => tuple_get_hash
        procedure, pass(lhs), public :: equals => tuple_equals
        final :: tuple_finalize
    end type

    !> Constructs a tuple containing between two and eight elements.
    !!
    !! The generic constructor selects an overload according to the number of
    !! supplied arguments; there are no optional arguments. Each argument is
    !! copied into the tuple. Scalars keep their dynamic type, and rank-one
    !! arrays are stored as `array` iterables. Arguments of higher rank are not
    !! supported.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! t = tuple(a, b)
    !! t = tuple(a, b, c)
    !! ...
    !! t = tuple(a, b, c, d, e, f, g, h)
    !! ...
    !! @endcode
    !!
    !! @ingroup group_tuple
    interface tuple
        module procedure :: tuple_2
        module procedure :: tuple_3
        module procedure :: tuple_4
        module procedure :: tuple_5
        module procedure :: tuple_6
        module procedure :: tuple_7
        module procedure :: tuple_8
    end interface

    !> Returns the number of elements in a tuple.
    !!
    !! Module-level form of the `size` type-bound procedure, so that both
    !! `t%size()` and `size(t)` can be used.
    !!
    !! @param[in] this Tuple whose size is queried.
    !! @return The number of elements stored in the tuple.
    !!
    !! @ingroup group_tuple
    interface size
        module procedure :: tuple_size
    end interface

contains

    !> @private
    function tuple_2(a, b) result(this)
        class(*), intent(in) :: a(..), b(..)
        type(tuple) :: this

        select rank (a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select

        select rank (b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        this%count = 2
    end function

    !> @private
    function tuple_3(a, b, c) result(this)
        class(*), intent(in) :: a(..), b(..), c(..)
        type(tuple) :: this

        select rank (a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select

        select rank (b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank (c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        this%count = 3
    end function

    !> @private
    function tuple_4(a, b, c, d) result(this)
        class(*), intent(in) :: a(..), b(..), c(..), d(..)
        type(tuple) :: this

        select rank (a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select

        select rank (b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank (c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        select rank (d)
        rank(0); allocate(this%item4, source=d)
        rank(1); allocate(this%item4, source=array(d))
        end select

        this%count = 4
    end function

    !> @private
    function tuple_5(a, b, c, d, e) result(this)
        class(*), intent(in) :: a(..), b(..), c(..), d(..), e(..)
        type(tuple) :: this

        select rank (a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select

        select rank (b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank (c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        select rank (d)
        rank(0); allocate(this%item4, source=d)
        rank(1); allocate(this%item4, source=array(d))
        end select

        select rank (e)
        rank(0); allocate(this%item5, source=e)
        rank(1); allocate(this%item5, source=array(e))
        end select

        this%count = 5
    end function

    !> @private
    function tuple_6(a, b, c, d, e, f) result(this)
        class(*), intent(in) :: a(..), b(..), c(..), d(..), e(..), f(..)
        type(tuple) :: this

        select rank (a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select

        select rank (b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank (c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        select rank (d)
        rank(0); allocate(this%item4, source=d)
        rank(1); allocate(this%item4, source=array(d))
        end select

        select rank (e)
        rank(0); allocate(this%item5, source=e)
        rank(1); allocate(this%item5, source=array(e))
        end select

        select rank (f)
        rank(0); allocate(this%item6, source=f)
        rank(1); allocate(this%item6, source=array(f))
        end select

        this%count = 6
    end function

    !> @private
    function tuple_7(a, b, c, d, e, f, g) result(this)
        class(*), intent(in) :: a(..), b(..), c(..), d(..), e(..), f(..), g(..)
        type(tuple) :: this

        select rank (a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select

        select rank (b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank (c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        select rank (d)
        rank(0); allocate(this%item4, source=d)
        rank(1); allocate(this%item4, source=array(d))
        end select

        select rank (e)
        rank(0); allocate(this%item5, source=e)
        rank(1); allocate(this%item5, source=array(e))
        end select

        select rank (f)
        rank(0); allocate(this%item6, source=f)
        rank(1); allocate(this%item6, source=array(f))
        end select

        select rank (g)
        rank(0); allocate(this%item7, source=g)
        rank(1); allocate(this%item7, source=array(g))
        end select

        this%count = 7
    end function

    !> @private
    function tuple_8(a, b, c, d, e, f, g, h) result(this)
        class(*), intent(in) :: a(..), b(..), c(..), d(..), e(..), f(..), g(..), h(..)
        type(tuple) :: this

        select rank (a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select

        select rank (b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank (c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        select rank (d)
        rank(0); allocate(this%item4, source=d)
        rank(1); allocate(this%item4, source=array(d))
        end select

        select rank (e)
        rank(0); allocate(this%item5, source=e)
        rank(1); allocate(this%item5, source=array(e))
        end select

        select rank (f)
        rank(0); allocate(this%item6, source=f)
        rank(1); allocate(this%item6, source=array(f))
        end select

        select rank (g)
        rank(0); allocate(this%item7, source=g)
        rank(1); allocate(this%item7, source=array(g))
        end select

        select rank (h)
        rank(0); allocate(this%item8, source=h)
        rank(1); allocate(this%item8, source=array(h))
        end select

        this%count = 8
    end function

    !> Returns a copy of the tuple element at the specified position.
    !!
    !! The returned value is allocated independently of the tuple.
    !! Modifying the returned value therefore does not modify the
    !! corresponding tuple element.
    !!
    !! @param[in] this Tuple from which the element is retrieved.
    !! @param[in] index One-based element position in the range
    !! `1` through `size(this)`.
    !! @return An allocated polymorphic copy of the selected element.
    !!
    !! An index outside the range `1` to `8` stops execution with an error.
    !! An index within that range but greater than `size(this)` is not
    !! checked and must not be used.
    !!
    !! @ingroup group_tuple
    function tuple_get(this, index) result(value)
        class(tuple), intent(in)    :: this
        integer, intent(in)         :: index
        class(*), allocatable :: value

        select case (index)
        case (1); allocate(value, source=this%item1)
        case (2); allocate(value, source=this%item2)
        case (3); allocate(value, source=this%item3)
        case (4); allocate(value, source=this%item4)
        case (5); allocate(value, source=this%item5)
        case (6); allocate(value, source=this%item6)
        case (7); allocate(value, source=this%item7)
        case (8); allocate(value, source=this%item8)
        case default
            error stop 'tuple: index out of bounds'
        end select
    end function

    !> Returns pointer access to the tuple element at the specified position.
    !!
    !! The returned pointer is associated with the element stored inside
    !! the tuple. Changes made through the pointer therefore affect the
    !! tuple element itself.
    !!
    !! The tuple must have the `target` attribute (or be accessed through a
    !! pointer) for the returned pointer to remain valid after the call.
    !!
    !! @param[in] this Tuple whose element is accessed.
    !! @param[in] index One-based element position in the range
    !! `1` through `size(this)`.
    !! @return A polymorphic pointer associated with the selected element.
    !! For an index greater than `size(this)` (and at most `8`), the pointer
    !! is disassociated.
    !!
    !! An index outside the range `1` to `8` stops execution with an error.
    !!
    !! @ingroup group_tuple
    function tuple_at(this, index) result(value)
        class(tuple), target, intent(in)    :: this
        integer, intent(in)                 :: index
        class(*), pointer :: value

        nullify(value)

        select case (index)
        case (1); value => this%item1
        case (2); value => this%item2
        case (3); value => this%item3
        case (4); value => this%item4
        case (5); value => this%item5
        case (6); value => this%item6
        case (7); value => this%item7
        case (8); value => this%item8
        case default
            error stop 'tuple: index out of bounds'
        end select
    end function

    !> Returns the number of elements in the tuple.
    !!
    !! @param[in] this Tuple whose size is queried.
    !! @return The number of elements stored in the tuple.
    !!
    !! @ingroup group_tuple
    pure integer function tuple_size(this)
        class(tuple), intent(in) :: this

        tuple_size = this%count
    end function

    !> Computes the hash value of the tuple.
    !!
    !! The hash is computed from the hashes of the elements in their tuple
    !! order. The accumulated value is initialized with the FNV-1a offset
    !! basis; each element hash is incorporated using XOR followed by
    !! multiplication by the FNV prime.
    !!
    !! @param[in] this Tuple to hash.
    !! @return The tuple hash as an `int64` value.
    !!
    !! @ingroup group_tuple
    function tuple_get_hash(this) result(hash)
        class(tuple), intent(in) :: this
        integer(i8) :: hash
        !private
        integer(i8) :: item_hash
        integer :: i

        hash = FNV_OFFSET

        do i = 1, this%count
            select case (i)
            case (1); item_hash = .hash. this%item1
            case (2); item_hash = .hash. this%item2
            case (3); item_hash = .hash. this%item3
            case (4); item_hash = .hash. this%item4
            case (5); item_hash = .hash. this%item5
            case (6); item_hash = .hash. this%item6
            case (7); item_hash = .hash. this%item7
            case (8); item_hash = .hash. this%item8
            case default; error stop 'tuple: index out of bounds'
            end select

            hash = ieor(hash, item_hash)
            hash = hash * FNV_PRIME
        end do

    end function

    !> Converts the tuple to its textual representation.
    !!
    !! Elements are converted individually using `.tostring.` and joined
    !! with `, ` between them. The complete representation is enclosed
    !! in braces.
    !!
    !! For example, a tuple containing `1`, `"two"`, and `3` is represented
    !! as `{1, two, 3}` according to the string conversion of its elements.
    !!
    !! @param[in] this Tuple to convert.
    !! @return An allocatable character string containing the tuple
    !! representation.
    !!
    !! @ingroup group_tuple
    function tuple_to_string(this) result(str)
        class(tuple), intent(in)    :: this
        character(:), allocatable   :: str
        !private
        character(:), allocatable   :: item
        integer :: i

        str = '{'

        do i = 1, this%count
            if (i > 1) str = str // ', '

            select case (i)
            case (1); item = .tostring. this%item1
            case (2); item = .tostring. this%item2
            case (3); item = .tostring. this%item3
            case (4); item = .tostring. this%item4
            case (5); item = .tostring. this%item5
            case (6); item = .tostring. this%item6
            case (7); item = .tostring. this%item7
            case (8); item = .tostring. this%item8
            case default; error stop 'tuple: index out of bounds'
            end select

            str = str // item
        end do

        str = str // '}'
    end function

    !> Compares two tuples element by element.
    !!
    !! Two values are equal when the right-hand operand is also a `tuple`,
    !! both tuples contain the same number of elements, and every
    !! corresponding pair of elements compares equal using `.equals.`.
    !!
    !! Element order is significant.
    !!
    !! @param[in] lhs Tuple on the left-hand side of the comparison.
    !! @param[in] rhs Equatable value on the right-hand side.
    !! @return `.true.` when both operands are tuples with equal
    !! corresponding elements; `.false.` otherwise.
    !!
    !! @ingroup group_tuple
    logical function tuple_equals(lhs, rhs) result(res)
        class(tuple), intent(in)        :: lhs
        class(equatable), intent(in)    :: rhs
        !private
        integer :: i

        select type (rhs)
        type is (tuple)
            res = lhs%count == rhs%count
            if (.not. res) return
            do i = 1, lhs%count
                select case (i)
                case (1); res = lhs%item1 .equals. rhs%item1
                case (2); res = lhs%item2 .equals. rhs%item2
                case (3); res = lhs%item3 .equals. rhs%item3
                case (4); res = lhs%item4 .equals. rhs%item4
                case (5); res = lhs%item5 .equals. rhs%item5
                case (6); res = lhs%item6 .equals. rhs%item6
                case (7); res = lhs%item7 .equals. rhs%item7
                case (8); res = lhs%item8 .equals. rhs%item8
                case default; error stop 'tuple: index out of bounds'
                end select

                if (.not. res) exit
            end do
        class default
            res = .false.
        end select

    end function

    !> @private
    subroutine tuple_finalize(this)
        type(tuple), intent(inout) :: this

        if (allocated(this%item1)) deallocate(this%item1)
        if (allocated(this%item2)) deallocate(this%item2)
        if (allocated(this%item3)) deallocate(this%item3)
        if (allocated(this%item4)) deallocate(this%item4)
        if (allocated(this%item5)) deallocate(this%item5)
        if (allocated(this%item6)) deallocate(this%item6)
        if (allocated(this%item7)) deallocate(this%item7)
        if (allocated(this%item8)) deallocate(this%item8)

        this%count = 0
    end subroutine
end module

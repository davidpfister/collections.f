!> @file
!! @defgroup group_object Object
!! Defines the common object abstraction and generic services for string conversion and hashing.
!!
!! The module provides a common base type for library objects through the abstract
!! `object` type. Objects provide a textual representation and a hash value, while
!! the module also supplies generic operations for obtaining those properties from
!! arbitrary values.
!!
!! For intrinsic values, string conversion uses type-specific formatted output.
!! Values that extend `object` delegate string conversion and hashing to their
!! type-bound procedures. Other values can still be hashed by converting their
!! storage representation to bytes and applying the FNV-1a algorithm.
!!
!! The module also provides `to_bytes` for obtaining the storage representation of
!! an arbitrary value as an array of one-byte integers.
!!
!! @section module_examples Examples
!!
!! A value can be converted to a string through either the `.tostring.` operator
!! or the `tostring` generic:
!!
!! @code{.f90}
!! integer :: value
!! character(:), allocatable :: text
!!
!! value = 42
!! text = .tostring. value
!! ! Equivalent:
!! text = tostring(value)
!! @endcode
!!
!! The same generic operation works with objects that provide their own textual
!! representation:
!!
!! @code{.f90}
!! class(object), allocatable :: value
!! character(:), allocatable :: text
!!
!! ! value is allocated with a concrete object implementation.
!! text = value%to_string()
!! text = .tostring. value
!! @endcode
!!
!! Hash values can be obtained with either the `.hash.` operator or the `hash`
!! generic:
!!
!! @code{.f90}
!! integer(i8) :: value_hash
!! integer :: value
!!
!! value = 42
!! value_hash = .hash. value
!! ! Equivalent:
!! value_hash = hash(value)
!! @endcode
!!
!! Raw bytes can be obtained and hashed explicitly:
!!
!! @code{.f90}
!! integer(i1), allocatable :: bytes(:)
!! integer(i8) :: value_hash
!! integer :: value
!!
!! value = 42
!! call to_bytes(value, bytes)
!! value_hash = fnv1a(bytes)
!! @endcode

module collections_object
    use, intrinsic :: iso_fortran_env, only : i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_equatable, only: equatable, operator(.equals.)

    implicit none; private

    public :: operator(.equals.), operator(.tostring.), operator(.hash.), tostring, hash
    public :: equatable
    public :: to_bytes, fnv1a

    !> @brief Abstract base type for objects with textual and hash representations.
    !!
    !! The `object` type defines the common protocol used by library objects.
    !! A concrete object must provide a textual representation through
    !! @ref object::to_string and a hash value through @ref object::get_hash.
    !!
    !! The type also provides formatted I/O through the Fortran `DT`-style
    !! formatted output mechanism. Formatted output delegates to
    !! @ref object::to_string.
    !!
    !! The type extends @ref equatable, so concrete objects also participate in
    !! the library's equality abstraction.
    !!
    !! @ingroup group_object
    type, abstract, extends(equatable), public :: object
    contains
        procedure(object_to_string_x), deferred, public :: to_string
        procedure(object_hash_x), deferred, public      :: get_hash
        procedure, pass(this), private                  :: object_write_formatted
        generic :: write(formatted)     => object_write_formatted
    end type

    !> Returns the textual representation of the object.
    !!
    !! Concrete object types implement this deferred procedure to provide
    !! their canonical textual representation.
    !!
    !! @param[in] this Object whose textual representation is requested.
    !! @return Allocatable character string containing the representation.
    !!
    !! @ingroup group_object
    abstract interface
        function object_to_string_x(this) result(res)
            import
            implicit none
            class(object), intent(in) :: this
            character(:), allocatable :: res
        end function
    end interface

    !> Returns the hash value of the object.
    !!
    !! Concrete object types implement this deferred procedure to provide
    !! the hash value used by hash-based collection operations.
    !!
    !! @param[in] this Object whose hash value is requested.
    !! @return 64-bit integer hash value.
    !!
    !! @ingroup group_object
    abstract interface
        integer(i8) function object_hash_x(this)
            import
            implicit none
            class(object), intent(in) :: this
        end function
    end interface
    
    !> @brief Converts a value to its textual representation.
    !!
    !! The operator applies the same conversion rules as @ref tostring.
    !! Intrinsic values are formatted according to their intrinsic type.
    !! Values extending @ref object delegate to their `to_string` procedure.
    !! Values of unsupported types are represented by `?`.
    !!
    !! @ingroup group_object
    interface operator(.tostring.)
        module procedure :: object_to_string
    end interface
    
    !> @brief Computes the hash value of a value.
    !!
    !! The operator applies the same hashing rules as @ref hash. Objects that
    !! extend @ref object delegate hashing to their `get_hash` procedure.
    !! Other values are converted to bytes and hashed with @ref fnv1a.
    !!
    !! @ingroup group_object
    interface operator(.hash.)
        module procedure :: object_get_hash
    end interface

    !> @brief Generic function for obtaining a textual representation.
    !!
    !! This generic provides the named-function form of the `.tostring.`
    !! operation.
    !!
    !! @ingroup group_object
    interface tostring
            module procedure :: object_to_string
    end interface

    !> @brief Generic function for obtaining a hash value.
    !!
    !! This generic provides the named-function form of the `.hash.` operation.
    !!
    !! @ingroup group_object
    interface hash
            module procedure :: object_get_hash
    end interface

contains

    !> @brief Computes an FNV-1a hash from a byte sequence.
    !!
    !! The procedure initializes the hash with the FNV-1a offset basis and
    !! processes each byte by XORing it into the hash followed by multiplication
    !! by the FNV-1a prime.
    !!
    !! The input bytes are interpreted as unsigned byte values before they
    !! participate in the hash calculation.
    !!
    !! The procedure is pure and does not modify the input array.
    !!
    !! @param[in] bytes Byte sequence to hash.
    !! @return 64-bit FNV-1a hash value.
    !!
    !! @ingroup group_object
    pure function fnv1a(bytes) result(res)
        integer(i1), intent(in) :: bytes(:)
        integer(i8) :: res
        !private
        integer :: i
        integer(i8) :: byte

        integer(i8), parameter :: FNV_OFFSET = int(z'CBF29CE484222325',i8)
        integer(i8), parameter :: FNV_PRIME  = int(z'100000001B3',i8)

        res = FNV_OFFSET
        do i = 1, size(bytes)
            byte = iand(int(bytes(i),i8),int(z'FF',i8))
            res = ieor(res, byte)
            res = res*FNV_PRIME
        end do
    end function

    !> @brief Copies the storage representation of a value into bytes.
    !!
    !! The procedure allocates an integer-byte array whose size corresponds to
    !! the storage size of `value` and transfers the value's storage
    !! representation into that array.
    !!
    !! This operation exposes the value's raw storage representation; it does
    !! not define a portable serialization format.
    !!
    !! @param[in] value Value whose storage representation is requested.
    !! @param[out] bytes Allocated byte array containing the transferred storage
    !! representation.
    !!
    !! @ingroup group_object
    pure subroutine to_bytes(value, bytes)
        class(*), intent(in)                    :: value
        integer(i1), allocatable, intent(out)   :: bytes(:)
        !private
        integer :: n

        n = storage_size(value)/8
        allocate(bytes(n))
        bytes = transfer(value,bytes)
    end subroutine

    !> @brief Writes an object using its textual representation.
    !!
    !! This is the implementation behind the `write(formatted)` binding of
    !! @ref object. It obtains the string returned by @ref object::to_string
    !! and writes it to the supplied unit.
    !!
    !! @param[in] this Object to write.
    !! @param[in] unit Fortran I/O unit receiving the representation.
    !! @param[in] iotype I/O edit descriptor supplied by the formatted I/O
    !! framework.
    !! @param[in] v_list I/O control values supplied by the formatted I/O
    !! framework.
    !! @param[out] iostat I/O status returned by the write operation.
    !! @param[inout] iomsg I/O message associated with the write operation.
    !!
    !! @private
    subroutine object_write_formatted(this, unit, iotype, v_list, iostat, iomsg)
        class(object), intent(in)   :: this
        integer, intent(in)         :: unit
        character(*), intent(in)    :: iotype
        integer, intent(in)         :: v_list(:)
        integer, intent(out)        :: iostat
        character(*), intent(inout) :: iomsg
        !private
        character(:), allocatable :: str

        iostat = 0; iomsg = ''

        str = this%to_string()
        write(unit,'(A)', iostat = iostat, iomsg = iomsg) str
    end subroutine
    
    !> @brief Converts an arbitrary value to a string.
    !!
    !! Intrinsic numeric and logical values are formatted using the formats
    !! defined by the implementation. Character values are returned directly.
    !! Values extending @ref object delegate to their `to_string` procedure.
    !! Values that do not match one of the supported intrinsic cases or
    !! `object` are represented by `?`.
    !!
    !! The returned string is trimmed and left-adjusted.
    !!
    !! @param[in] value Value to convert.
    !! @return Allocatable character string containing the textual
    !! representation.
    !!
    !! @ingroup group_object
    function object_to_string(value) result(res)
        class(*), intent(in) :: value
        character(:), allocatable :: res

        allocate(character(100)::res)
        select type (value)
        type is (integer(i1));  write(res, '(I4)') value
        type is (integer(i2));  write(res, '(I6)') value
        type is (integer(i4));  write(res, '(I11)') value
        type is (integer(i8));  write(res, '(I20)') value
        type is (real(r4));     write(res, '(E13.6E2)') value
        type is (real(r8));     write(res, '(E23.15E3)') value
#ifdef _R16
        type is (real(r16));    write(res, '(E42.33E4)') value
#endif
        type is (complex(r4));  write(res, '(E13.6E2)') value
        type is (complex(r8));  write(res, '(E23.15E3)') value
#ifdef _R16
        type is (complex(r16)); write(res, '(E42.33E4)') value
#endif
        type is (logical);      write(res, '(L1)') value
        type is (character(*)); res = value
        class is (object);      res = value%to_string()
        class default;          res = '?'
        end select
        res = trim(adjustl(res))
    end function
    
    !> @brief Returns the hash value associated with a value.
    !!
    !! Values extending @ref object use their type-bound @ref object::get_hash
    !! procedure. Other values are converted to their storage representation
    !! with @ref to_bytes and that representation is hashed with @ref fnv1a.
    !!
    !! @param[in] value Value to hash.
    !! @return 64-bit hash value.
    !!
    !! @ingroup group_object
    function object_get_hash(value) result(res)
        class(*), intent(in) :: value
        integer(i8) :: res
        !private
        integer(i1), allocatable :: bytes(:)

        select type (value)
        class is (object)
            res = value%get_hash()
        class default
            call to_bytes(value, bytes)
            res = fnv1a(bytes)
        end select
    end function
end module
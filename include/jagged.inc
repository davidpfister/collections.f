/*
 * fx_collections_jagged.inc
 *
 * Generate one concrete jagged-array implementation.
 *
 * Usage:
 *
 * #define T int32
 * #include "fx_collections_jagged.inc"
 * #undef T
 *
 * #define T string
 * #include "fx_collections_jagged.inc"
 * #undef T
 *
 * #define T object
 * #include "fx_collections_jagged.inc"
 * #undef T
 */

#ifndef T
#error "T must be defined before including fx_collections_jagged.inc"
#endif

#include "macro.inc"

/*
 * ============================================================================
 * TYPE
 * ============================================================================
 */

#define JAGGED_TYPE_int8          integer(i1)
#define JAGGED_TYPE_int16         integer(i2)
#define JAGGED_TYPE_int32         integer(i4)
#define JAGGED_TYPE_int64         integer(i8)
#define JAGGED_TYPE_real32        real(r4)
#define JAGGED_TYPE_real64        real(r8)
#define JAGGED_TYPE_real128       real(r16)
#define JAGGED_TYPE_complex32     complex(r4)
#define JAGGED_TYPE_complex64     complex(r8)
#define JAGGED_TYPE_complex128    complex(r16)
#define JAGGED_TYPE_logical       logical
#define JAGGED_TYPE_string        character(:)
#define JAGGED_TYPE_object        class(object)
#define JAGGED_TYPE_equatable     class(equatable)
#define JAGGED_TYPE_any           class(*)
/*
 * ============================================================================
 * DUMMY TYPE
 * ============================================================================
 */
#define JAGGED_DUMMY_int8          integer(i1)
#define JAGGED_DUMMY_int16         integer(i2)
#define JAGGED_DUMMY_int32         integer(i4)
#define JAGGED_DUMMY_int64         integer(i8)
#define JAGGED_DUMMY_real32        real(r4)
#define JAGGED_DUMMY_real64        real(r8)
#define JAGGED_DUMMY_real128       real(r16)
#define JAGGED_DUMMY_complex32     complex(r4)
#define JAGGED_DUMMY_complex64     complex(r8)
#define JAGGED_DUMMY_complex128    complex(r16)
#define JAGGED_DUMMY_logical       logical
#define JAGGED_DUMMY_string        character(*)
#define JAGGED_DUMMY_object        class(object)
#define JAGGED_DUMMY_equatable     class(equatable)
#define JAGGED_DUMMY_any           class(*)
/*
 * ============================================================================
 * COMPONENT TYPE
 * ============================================================================
 *
 * Each jagged element owns an allocatable rank-1 array.
 */
#define JAGGED_COMPONENT_int8          integer(i1), allocatable
#define JAGGED_COMPONENT_int16         integer(i2), allocatable
#define JAGGED_COMPONENT_int32         integer(i4), allocatable
#define JAGGED_COMPONENT_int64         integer(i8), allocatable
#define JAGGED_COMPONENT_real32        real(r4), allocatable
#define JAGGED_COMPONENT_real64        real(r8), allocatable
#define JAGGED_COMPONENT_real128       real(r16), allocatable
#define JAGGED_COMPONENT_complex32     complex(r4), allocatable
#define JAGGED_COMPONENT_complex64     complex(r8), allocatable
#define JAGGED_COMPONENT_complex128    complex(r16), allocatable
#define JAGGED_COMPONENT_logical       logical, allocatable
#define JAGGED_COMPONENT_string        character(:), allocatable
#define JAGGED_COMPONENT_object        class(object), allocatable
#define JAGGED_COMPONENT_equatable     class(equatable), allocatable
#define JAGGED_COMPONENT_any           class(*), allocatable
/*
 * ============================================================================
 * DISPATCH
 * ============================================================================
 */
#define JAGGED_IS_STRING_int8          0
#define JAGGED_IS_STRING_int16         0
#define JAGGED_IS_STRING_int32         0
#define JAGGED_IS_STRING_int64         0
#define JAGGED_IS_STRING_real32        0
#define JAGGED_IS_STRING_real64        0
#define JAGGED_IS_STRING_real128       0
#define JAGGED_IS_STRING_complex32     0
#define JAGGED_IS_STRING_complex64     0
#define JAGGED_IS_STRING_complex128    0
#define JAGGED_IS_STRING_logical       0
#define JAGGED_IS_STRING_string        1
#define JAGGED_IS_STRING_object        0
#define JAGGED_IS_STRING_equatable     0
#define JAGGED_IS_STRING_any           0
#define JAGGED_IS_OBJECT_int8          0
#define JAGGED_IS_OBJECT_int16         0
#define JAGGED_IS_OBJECT_int32         0
#define JAGGED_IS_OBJECT_int64         0
#define JAGGED_IS_OBJECT_real32        0
#define JAGGED_IS_OBJECT_real64        0
#define JAGGED_IS_OBJECT_real128       0
#define JAGGED_IS_OBJECT_complex32     0
#define JAGGED_IS_OBJECT_complex64     0
#define JAGGED_IS_OBJECT_complex128    0
#define JAGGED_IS_OBJECT_logical       0
#define JAGGED_IS_OBJECT_string        0
#define JAGGED_IS_OBJECT_object        1
#define JAGGED_IS_OBJECT_equatable     0
#define JAGGED_IS_OBJECT_any           0
#define JAGGED_IS_EQUATABLE_int8          0
#define JAGGED_IS_EQUATABLE_int16         0
#define JAGGED_IS_EQUATABLE_int32         0
#define JAGGED_IS_EQUATABLE_int64         0
#define JAGGED_IS_EQUATABLE_real32        0
#define JAGGED_IS_EQUATABLE_real64        0
#define JAGGED_IS_EQUATABLE_real128       0
#define JAGGED_IS_EQUATABLE_complex32     0
#define JAGGED_IS_EQUATABLE_complex64     0
#define JAGGED_IS_EQUATABLE_complex128    0
#define JAGGED_IS_EQUATABLE_logical       0
#define JAGGED_IS_EQUATABLE_string        0
#define JAGGED_IS_EQUATABLE_object        0
#define JAGGED_IS_EQUATABLE_equatable     1
#define JAGGED_IS_EQUATABLE_any           0
#define JAGGED_IS_ANY_int8             0
#define JAGGED_IS_ANY_int16            0
#define JAGGED_IS_ANY_int32            0
#define JAGGED_IS_ANY_int64            0
#define JAGGED_IS_ANY_real32           0
#define JAGGED_IS_ANY_real64           0
#define JAGGED_IS_ANY_real128          0
#define JAGGED_IS_ANY_complex32        0
#define JAGGED_IS_ANY_complex64        0
#define JAGGED_IS_ANY_complex128       0
#define JAGGED_IS_ANY_logical          0
#define JAGGED_IS_ANY_string           0
#define JAGGED_IS_ANY_object           0
#define JAGGED_IS_ANY_equatable        0
#define JAGGED_IS_ANY_any              1
/*
 * ============================================================================
 * HELPERS
 * ============================================================================
 */
#define JAGGED_TYPE(T) MACRO_CAT2(JAGGED_TYPE_,T)
#define JAGGED_DUMMY(T) MACRO_CAT2(JAGGED_DUMMY_,T)
#define JAGGED_COMPONENT(T) MACRO_CAT2(JAGGED_COMPONENT_,T)
#define JAGGED_IS_STRING(T) MACRO_CAT2(JAGGED_IS_STRING_,T)
#define JAGGED_IS_OBJECT(T) MACRO_CAT2(JAGGED_IS_OBJECT_,T)
#define JAGGED_IS_EQUATABLE(T) MACRO_CAT2(JAGGED_IS_EQUATABLE_,T)
#define JAGGED_IS_ANY(T) MACRO_CAT2(JAGGED_IS_ANY_,T)
#define JAGGED_TYPE_NAME(T) MACRO_CAT2(jagged_,T)
#define JAGGED_MODULE_NAME(T) MACRO_CAT2(fx_collections_jagged_,T)

module JAGGED_MODULE_NAME(T)
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: JAGGED_TYPE_NAME(T)
		JAGGED_COMPONENT(T) :: values(:)
	end type

	interface size
        module procedure :: JAGGED_TYPE_NAME(T)_size
    end interface
    
    interface add
        module procedure :: JAGGED_TYPE_NAME(T)_add
#if JAGGED_IS_ANY(T) == 0
        module procedure :: JAGGED_TYPE_NAME(T)_add_range
#endif
    end interface
    
    interface clear
        module procedure :: JAGGED_TYPE_NAME(T)_clear
    end interface
contains

	pure integer function JAGGED_TYPE_NAME(T)_size(this) result(res)
		type(JAGGED_TYPE_NAME(T)), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine JAGGED_TYPE_NAME(T)_add(this, values)
		type(JAGGED_TYPE_NAME(T)), allocatable, intent(inout) :: this(:)
		JAGGED_DUMMY(T), intent(in) :: values(:)

		type(JAGGED_TYPE_NAME(T)), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine JAGGED_TYPE_NAME(T)_add_range(this, values)
		type(JAGGED_TYPE_NAME(T)), allocatable, intent(inout) :: this(:)
		type(JAGGED_TYPE_NAME(T)), intent(in) :: values(:)

		type(JAGGED_TYPE_NAME(T)), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine JAGGED_TYPE_NAME(T)_clear(this)
		type(JAGGED_TYPE_NAME(T)), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

/*
 * ============================================================================
 * CLEANUP
 * ============================================================================
 */

#undef JAGGED_TYPE
#undef JAGGED_DUMMY
#undef JAGGED_COMPONENT

#undef JAGGED_IS_STRING
#undef JAGGED_IS_OBJECT
#undef JAGGED_IS_EQUATABLE
#undef JAGGED_IS_ANY

#undef JAGGED_TYPE_NAME
#undef JAGGED_MODULE_NAME

#undef JAGGED_TYPE_int8
#undef JAGGED_TYPE_int16
#undef JAGGED_TYPE_int32
#undef JAGGED_TYPE_int64
#undef JAGGED_TYPE_real32
#undef JAGGED_TYPE_real64
#undef JAGGED_TYPE_real128
#undef JAGGED_TYPE_complex32
#undef JAGGED_TYPE_complex64
#undef JAGGED_TYPE_complex128
#undef JAGGED_TYPE_logical
#undef JAGGED_TYPE_string
#undef JAGGED_TYPE_object
#undef JAGGED_TYPE_equatable
#undef JAGGED_TYPE_any

#undef JAGGED_DUMMY_int8
#undef JAGGED_DUMMY_int16
#undef JAGGED_DUMMY_int32
#undef JAGGED_DUMMY_int64
#undef JAGGED_DUMMY_real32
#undef JAGGED_DUMMY_real64
#undef JAGGED_DUMMY_real128
#undef JAGGED_DUMMY_complex32
#undef JAGGED_DUMMY_complex64
#undef JAGGED_DUMMY_complex128
#undef JAGGED_DUMMY_logical
#undef JAGGED_DUMMY_string
#undef JAGGED_DUMMY_object
#undef JAGGED_DUMMY_equatable
#undef JAGGED_DUMMY_any

#undef JAGGED_COMPONENT_int8
#undef JAGGED_COMPONENT_int16
#undef JAGGED_COMPONENT_int32
#undef JAGGED_COMPONENT_int64
#undef JAGGED_COMPONENT_real32
#undef JAGGED_COMPONENT_real64
#undef JAGGED_COMPONENT_real128
#undef JAGGED_COMPONENT_complex32
#undef JAGGED_COMPONENT_complex64
#undef JAGGED_COMPONENT_complex128
#undef JAGGED_COMPONENT_logical
#undef JAGGED_COMPONENT_string
#undef JAGGED_COMPONENT_object
#undef JAGGED_COMPONENT_equatable
#undef JAGGED_COMPONENT_any

#undef JAGGED_IS_STRING_int8
#undef JAGGED_IS_STRING_int16
#undef JAGGED_IS_STRING_int32
#undef JAGGED_IS_STRING_int64
#undef JAGGED_IS_STRING_real32
#undef JAGGED_IS_STRING_real64
#undef JAGGED_IS_STRING_real128
#undef JAGGED_IS_STRING_complex32
#undef JAGGED_IS_STRING_complex64
#undef JAGGED_IS_STRING_complex128
#undef JAGGED_IS_STRING_logical
#undef JAGGED_IS_STRING_string
#undef JAGGED_IS_STRING_object
#undef JAGGED_IS_STRING_equatable
#undef JAGGED_IS_STRING_any

#undef JAGGED_IS_OBJECT_int8
#undef JAGGED_IS_OBJECT_int16
#undef JAGGED_IS_OBJECT_int32
#undef JAGGED_IS_OBJECT_int64
#undef JAGGED_IS_OBJECT_real32
#undef JAGGED_IS_OBJECT_real64
#undef JAGGED_IS_OBJECT_real128
#undef JAGGED_IS_OBJECT_complex32
#undef JAGGED_IS_OBJECT_complex64
#undef JAGGED_IS_OBJECT_complex128
#undef JAGGED_IS_OBJECT_logical
#undef JAGGED_IS_OBJECT_string
#undef JAGGED_IS_OBJECT_object
#undef JAGGED_IS_OBJECT_equatable
#undef JAGGED_IS_OBJECT_any

#undef JAGGED_IS_EQUATABLE_int8
#undef JAGGED_IS_EQUATABLE_int16
#undef JAGGED_IS_EQUATABLE_int32
#undef JAGGED_IS_EQUATABLE_int64
#undef JAGGED_IS_EQUATABLE_real32
#undef JAGGED_IS_EQUATABLE_real64
#undef JAGGED_IS_EQUATABLE_real128
#undef JAGGED_IS_EQUATABLE_complex32
#undef JAGGED_IS_EQUATABLE_complex64
#undef JAGGED_IS_EQUATABLE_complex128
#undef JAGGED_IS_EQUATABLE_logical
#undef JAGGED_IS_EQUATABLE_string
#undef JAGGED_IS_EQUATABLE_object
#undef JAGGED_IS_EQUATABLE_equatable
#undef JAGGED_IS_EQUATABLE_any

#undef JAGGED_IS_ANY_int8
#undef JAGGED_IS_ANY_int16
#undef JAGGED_IS_ANY_int32
#undef JAGGED_IS_ANY_int64
#undef JAGGED_IS_ANY_real32
#undef JAGGED_IS_ANY_real64
#undef JAGGED_IS_ANY_real128
#undef JAGGED_IS_ANY_complex32
#undef JAGGED_IS_ANY_complex64
#undef JAGGED_IS_ANY_logical
#undef JAGGED_IS_ANY_string
#undef JAGGED_IS_ANY_object
#undef JAGGED_IS_ANY_equatable
#undef JAGGED_IS_ANY_any
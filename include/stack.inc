/*
 * collections_stack.inc
 *
 * Generate one concrete stack implementation.
 *
 * Usage:
 *
 * #define T int32
 * #include "stack.inc"
 * #undef T
 *
 * #define T real64
 * #include "stack.inc"
 * #undef T
 *
 * #define T string
 * #include "stack.inc"
 * #undef T
 *
 * #define T object
 * #include "stack.inc"
 * #undef T
 *
 * #define T equatable
 * #include "stack.inc"
 * #undef T
 *
 * #define T any
 * #include "stack.inc"
 * #undef T
 *
 * Or for a custom derived type (stored by value):
 *
 * #define T my_type
 * #define STACK_MODULE_TYPE my_type_m
 * #include "stack.inc"
 * #undef STACK_MODULE_TYPE
 * #undef T
 */
#ifndef T
#error "T must be defined before including stack.inc"
#endif
#include "macro.inc"
/*
 * ============================================================================
 * TYPE
 * ============================================================================
 */
#define STACK_TYPE_int8          integer(i1)
#define STACK_TYPE_int16         integer(i2)
#define STACK_TYPE_int32         integer(i4)
#define STACK_TYPE_int64         integer(i8)
#define STACK_TYPE_real32        real(r4)
#define STACK_TYPE_real64        real(r8)
#define STACK_TYPE_real128       real(r16)
#define STACK_TYPE_complex32     complex(r4)
#define STACK_TYPE_complex64     complex(r8)
#define STACK_TYPE_complex128    complex(r16)
#define STACK_TYPE_logical       logical
#define STACK_TYPE_string        character(:)
#define STACK_TYPE_object        class(object)
#define STACK_TYPE_equatable     class(equatable)
#define STACK_TYPE_any           class(*)
/*
 * ============================================================================
 * KIND
 * ============================================================================
 */
#define STACK_KIND_int8          i1
#define STACK_KIND_int16         i2
#define STACK_KIND_int32         i4
#define STACK_KIND_int64         i8
#define STACK_KIND_real32        r4
#define STACK_KIND_real64        r8
#define STACK_KIND_real128       r16
#define STACK_KIND_complex32     r4
#define STACK_KIND_complex64     r8
#define STACK_KIND_complex128    r16
#define STACK_KIND_logical
#define STACK_KIND_string
#define STACK_KIND_object
#define STACK_KIND_equatable
#define STACK_KIND_any
/*
 * ============================================================================
 * DISPATCH
 * ============================================================================
 */
#define STACK_IS_OBJECT_int8        0
#define STACK_IS_OBJECT_int16       0
#define STACK_IS_OBJECT_int32       0
#define STACK_IS_OBJECT_int64       0
#define STACK_IS_OBJECT_real32      0
#define STACK_IS_OBJECT_real64      0
#define STACK_IS_OBJECT_real128     0
#define STACK_IS_OBJECT_complex32   0
#define STACK_IS_OBJECT_complex64   0
#define STACK_IS_OBJECT_complex128  0
#define STACK_IS_OBJECT_logical     0
#define STACK_IS_OBJECT_string      0
#define STACK_IS_OBJECT_object      1
#define STACK_IS_OBJECT_equatable   0
#define STACK_IS_OBJECT_any         0
#define STACK_IS_EQUATABLE_int8        0
#define STACK_IS_EQUATABLE_int16       0
#define STACK_IS_EQUATABLE_int32       0
#define STACK_IS_EQUATABLE_int64       0
#define STACK_IS_EQUATABLE_real32      0
#define STACK_IS_EQUATABLE_real64      0
#define STACK_IS_EQUATABLE_real128     0
#define STACK_IS_EQUATABLE_complex32   0
#define STACK_IS_EQUATABLE_complex64   0
#define STACK_IS_EQUATABLE_complex128  0
#define STACK_IS_EQUATABLE_logical     0
#define STACK_IS_EQUATABLE_string      0
#define STACK_IS_EQUATABLE_object      0
#define STACK_IS_EQUATABLE_equatable   1
#define STACK_IS_EQUATABLE_any         0
#define STACK_IS_ANY_int8        0
#define STACK_IS_ANY_int16       0
#define STACK_IS_ANY_int32       0
#define STACK_IS_ANY_int64       0
#define STACK_IS_ANY_real32      0
#define STACK_IS_ANY_real64      0
#define STACK_IS_ANY_real128     0
#define STACK_IS_ANY_complex32   0
#define STACK_IS_ANY_complex64   0
#define STACK_IS_ANY_complex128  0
#define STACK_IS_ANY_logical     0
#define STACK_IS_ANY_string      0
#define STACK_IS_ANY_object      0
#define STACK_IS_ANY_equatable   0
#define STACK_IS_ANY_any         1
#define STACK_IS_STRING_int8        0
#define STACK_IS_STRING_int16       0
#define STACK_IS_STRING_int32       0
#define STACK_IS_STRING_int64       0
#define STACK_IS_STRING_real32      0
#define STACK_IS_STRING_real64      0
#define STACK_IS_STRING_real128     0
#define STACK_IS_STRING_complex32   0
#define STACK_IS_STRING_complex64   0
#define STACK_IS_STRING_complex128  0
#define STACK_IS_STRING_logical     0
#define STACK_IS_STRING_string      1
#define STACK_IS_STRING_object      0
#define STACK_IS_STRING_equatable   0
#define STACK_IS_STRING_any         0
/*
 * ============================================================================
 * HELPERS
 * ============================================================================
 */
/* Known type tokens; anything else is treated as a derived type name */
#define STACK_IS_KNOWN_int8 1
#define STACK_IS_KNOWN_int16 1
#define STACK_IS_KNOWN_int32 1
#define STACK_IS_KNOWN_int64 1
#define STACK_IS_KNOWN_real32 1
#define STACK_IS_KNOWN_real64 1
#define STACK_IS_KNOWN_real128 1
#define STACK_IS_KNOWN_complex32 1
#define STACK_IS_KNOWN_complex64 1
#define STACK_IS_KNOWN_complex128 1
#define STACK_IS_KNOWN_logical 1
#define STACK_IS_KNOWN_string 1
#define STACK_IS_KNOWN_object 1
#define STACK_IS_KNOWN_equatable 1
#define STACK_IS_KNOWN_any 1
#define STACK_IS_KNOWN(T)        MACRO_CAT2(STACK_IS_KNOWN_,T)
#if STACK_IS_KNOWN(T) == 1
#define STACK_TYPE(T)             MACRO_CAT2(STACK_TYPE_,T)
#define STACK_SELECT_TYPE(T)      STACK_TYPE(T)
#define STACK_KIND(T)             MACRO_CAT2(STACK_KIND_,T)
#else
#define STACK_TYPE(T)             type(T)
#define STACK_SELECT_TYPE(T)      T
#define STACK_KIND(T)
#endif
#define STACK_IS_OBJECT(T)        MACRO_CAT2(STACK_IS_OBJECT_,T)
#define STACK_IS_EQUATABLE(T)     MACRO_CAT2(STACK_IS_EQUATABLE_,T)
#define STACK_IS_ANY(T)           MACRO_CAT2(STACK_IS_ANY_,T)
#define STACK_IS_STRING(T)        MACRO_CAT2(STACK_IS_STRING_,T)
#define STACK_TYPE_NAME(T)        MACRO_CAT2(stack_,T)
#define STACK_MODULE_NAME(T)      MACRO_CAT2(collections_stack_,T)

module STACK_MODULE_NAME(T)
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable
#ifdef STACK_MODULE_TYPE
	use STACK_MODULE_TYPE, only: T
#endif

	implicit none; private

	public :: iterator, &
			push, &
			pop, &
			peek, &
			clear, &
			size, &
			is_empty, &
			capacity, &
			get_iterator
	
#if STACK_IS_OBJECT(T) == 1 || STACK_IS_EQUATABLE(T) == 1 || STACK_IS_ANY(T) == 1 || STACK_IS_STRING(T) == 1
	type, private :: STACK_TYPE_NAME(T)_item
		STACK_TYPE(T), allocatable :: value
	end type
#endif
	type, extends(iterator), public :: STACK_TYPE_NAME(T)_iterator
		private
		class(STACK_TYPE_NAME(T)), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => STACK_TYPE_NAME(T)_iterator_move_next
		procedure, pass(this), public :: reset     => STACK_TYPE_NAME(T)_iterator_reset

		procedure, pass(lhs), private :: assign => STACK_TYPE_NAME(T)_iterator_assign
		generic :: assignment(=) => assign

		final :: STACK_TYPE_NAME(T)_iterator_finalize
	end type

	type, extends(iterable), public :: STACK_TYPE_NAME(T)
	private
#if STACK_IS_OBJECT(T) == 1 || STACK_IS_EQUATABLE(T) == 1 || STACK_IS_ANY(T) == 1 || STACK_IS_STRING(T) == 1
		type(STACK_TYPE_NAME(T)_item), allocatable :: items(:)
#else
		STACK_TYPE(T), allocatable :: items(:)
#endif
		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => STACK_TYPE_NAME(T)_push
		procedure, pass(this), public :: pop          => STACK_TYPE_NAME(T)_pop
		procedure, pass(this), public :: peek         => STACK_TYPE_NAME(T)_peek
		procedure, pass(this), public :: clear        => STACK_TYPE_NAME(T)_clear
		procedure, pass(this), public :: size         => STACK_TYPE_NAME(T)_size
		procedure, pass(this), public :: is_empty     => STACK_TYPE_NAME(T)_is_empty
		procedure, pass(this), public :: capacity     => STACK_TYPE_NAME(T)_capacity
		procedure, pass(this), public :: get_iterator  => STACK_TYPE_NAME(T)_get_iterator
		final :: STACK_TYPE_NAME(T)_finalize
	end type

	interface push
		module procedure :: STACK_TYPE_NAME(T)_push
	end interface 
	
	interface pop
		module procedure :: STACK_TYPE_NAME(T)_pop
	end interface
	
	interface peek
		module procedure :: STACK_TYPE_NAME(T)_peek
	end interface
	
	interface clear
		module procedure :: STACK_TYPE_NAME(T)_clear
	end interface
	
	interface size
		module procedure :: STACK_TYPE_NAME(T)_size
	end interface
	
	interface is_empty
		module procedure :: STACK_TYPE_NAME(T)_is_empty
	end interface
	
	interface capacity
		module procedure :: STACK_TYPE_NAME(T)_capacity
	end interface
	
	interface get_iterator
		module procedure :: STACK_TYPE_NAME(T)_get_iterator
	end interface

	interface STACK_TYPE_NAME(T)
		module procedure :: STACK_TYPE_NAME(T)_from_array
		module procedure :: STACK_TYPE_NAME(T)_from_iterable
	end interface
	
contains

	function STACK_TYPE_NAME(T)_from_array(values) result(this)
#if STACK_IS_STRING(T) == 1
		character(*), intent(in) :: values(:)
#else
		STACK_TYPE(T), intent(in) :: values(:)
#endif
		type(STACK_TYPE_NAME(T)) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function


	function STACK_TYPE_NAME(T)_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(STACK_TYPE_NAME(T)) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())
#if STACK_IS_OBJECT(T) == 1
			select type (value => it%current)
			class is (object)
				call this%push(value)
			class default
				error stop macro_stringify(STACK_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#elif STACK_IS_EQUATABLE(T) == 1
			select type (value => it%current)
			class is (equatable)
				call this%push(value)
			class default
				error stop macro_stringify(STACK_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#elif STACK_IS_ANY(T) == 1
			call this%push(it%current)
#elif STACK_IS_STRING(T) == 1
			select type (value => it%current)
			type is (character(*))
				call this%push(value)
			class default
				error stop macro_stringify(STACK_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#else
			select type (value => it%current)
			type is (STACK_SELECT_TYPE(T))
				call this%push(value)
			class default
				error stop macro_stringify(STACK_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#endif
		end do
	end function

	subroutine STACK_TYPE_NAME(T)_push(this, value)
		class(STACK_TYPE_NAME(T)), intent(inout) :: this
#if STACK_IS_STRING(T) == 1
		character(*), intent(in) :: value
#else
		STACK_TYPE(T), intent(in) :: value
#endif

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call STACK_TYPE_NAME(T)_grow(this)
		end if

		this%used = this%used + 1
#if STACK_IS_OBJECT(T) == 1 || STACK_IS_EQUATABLE(T) == 1 || STACK_IS_ANY(T) == 1 || STACK_IS_STRING(T) == 1
		allocate(this%items(this%used)%value, source=value)
#else
		this%items(this%used) = value
#endif
	end subroutine

	function STACK_TYPE_NAME(T)_pop(this) result(value)
		class(STACK_TYPE_NAME(T)), intent(inout) :: this
#if STACK_IS_OBJECT(T) == 1 || STACK_IS_EQUATABLE(T) == 1 || STACK_IS_ANY(T) == 1 || STACK_IS_STRING(T) == 1
		STACK_TYPE(T), allocatable :: value
#else
		STACK_TYPE(T) :: value
#endif

		if (this%used == 0) then
			error stop macro_stringify(STACK_TYPE_NAME(T)) // ": stack is empty"
		end if
#if STACK_IS_OBJECT(T) == 1 || STACK_IS_EQUATABLE(T) == 1 || STACK_IS_STRING(T) == 1
		! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(this%used)%value)
			allocate(value, source=item)
		end associate
#elif STACK_IS_ANY(T) == 1
		if (allocated(this%items(this%used)%value)) then
			select type (v => this%items(this%used)%value)
            type is (character(*))
                allocate(value, source = v)
                deallocate(this%items(this%used)%value)
            class default
                call move_alloc(this%items(this%used)%value, value)
            end select
		end if
#else
		value = this%items(this%used)
#endif
		this%used = this%used - 1
	end function

	function STACK_TYPE_NAME(T)_peek(this) result(value)
		class(STACK_TYPE_NAME(T)), intent(in) :: this
#if STACK_IS_OBJECT(T) == 1 || STACK_IS_EQUATABLE(T) == 1 || STACK_IS_ANY(T) == 1 || STACK_IS_STRING(T) == 1
		STACK_TYPE(T), allocatable :: value
#else
		STACK_TYPE(T) :: value
#endif

		if (this%used == 0) then
			error stop macro_stringify(STACK_TYPE_NAME(T)) // ": stack is empty"
		end if
#if STACK_IS_OBJECT(T) == 1 || STACK_IS_EQUATABLE(T) == 1 || STACK_IS_ANY(T) == 1 || STACK_IS_STRING(T) == 1
		value = this%items(this%used)%value
#else
		value = this%items(this%used)
#endif
	end function

	subroutine STACK_TYPE_NAME(T)_clear(this)
		class(STACK_TYPE_NAME(T)), intent(inout) :: this
#if STACK_IS_OBJECT(T) == 1 || STACK_IS_EQUATABLE(T) == 1 || STACK_IS_ANY(T) == 1 || STACK_IS_STRING(T) == 1
		!private
		integer :: i

		do i = 1,this%used
			if (allocated(this%items(i)%value)) then
				deallocate(this%items(i)%value)
			end if
		end do
#endif
		this%used = 0
	end subroutine

	pure integer function STACK_TYPE_NAME(T)_size(this)
		class(STACK_TYPE_NAME(T)), intent(in) :: this

		STACK_TYPE_NAME(T)_size = this%used
	end function

	pure logical function STACK_TYPE_NAME(T)_is_empty(this)
		class(STACK_TYPE_NAME(T)), intent(in) :: this

		STACK_TYPE_NAME(T)_is_empty = this%used == 0
	end function

	pure integer function STACK_TYPE_NAME(T)_capacity(this)
		class(STACK_TYPE_NAME(T)), intent(in) :: this

		if (allocated(this%items)) then
			STACK_TYPE_NAME(T)_capacity = size(this%items)
		else
			STACK_TYPE_NAME(T)_capacity = 0
		end if
	end function

	subroutine STACK_TYPE_NAME(T)_grow(this)
		class(STACK_TYPE_NAME(T)), intent(inout) :: this
#if STACK_IS_OBJECT(T) == 1 || STACK_IS_EQUATABLE(T) == 1 || STACK_IS_ANY(T) == 1 || STACK_IS_STRING(T) == 1
		type(STACK_TYPE_NAME(T)_item), allocatable :: old(:)
#else
		STACK_TYPE(T), allocatable :: old(:)
#endif
		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))
#if STACK_IS_OBJECT(T) == 1 || STACK_IS_EQUATABLE(T) == 1 || STACK_IS_ANY(T) == 1 || STACK_IS_STRING(T) == 1	
		do i = 1,this%used
			call move_alloc(old(i)%value,this%items(i)%value)
		end do
#else
		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if
#endif
	end subroutine

	function STACK_TYPE_NAME(T)_get_iterator(this) result(it)
		class(STACK_TYPE_NAME(T)), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(STACK_TYPE_NAME(T)_iterator :: it)
		select type(it)
		type is (STACK_TYPE_NAME(T)_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function STACK_TYPE_NAME(T)_iterator_move_next(this)
		class(STACK_TYPE_NAME(T)_iterator), target, intent(inout) :: this

		STACK_TYPE_NAME(T)_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return
#if STACK_IS_OBJECT(T) == 1 || STACK_IS_EQUATABLE(T) == 1 || STACK_IS_ANY(T) == 1 || STACK_IS_STRING(T) == 1	
		this%current => this%stack%items(this%index)%value
#else
		this%current => this%stack%items(this%index)
#endif
		this%index = this%index - 1

		STACK_TYPE_NAME(T)_iterator_move_next = .true.
	end function

	subroutine STACK_TYPE_NAME(T)_iterator_reset(this)
		class(STACK_TYPE_NAME(T)_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine STACK_TYPE_NAME(T)_iterator_assign(lhs,rhs)
		class(STACK_TYPE_NAME(T)_iterator), intent(out) :: lhs
		type(STACK_TYPE_NAME(T)_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine STACK_TYPE_NAME(T)_iterator_finalize(this)
		type(STACK_TYPE_NAME(T)_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine STACK_TYPE_NAME(T)_finalize(this)
		type(STACK_TYPE_NAME(T)), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module
/*
 * ============================================================================
 * Cleanup
 * ============================================================================
 */
#undef STACK_TYPE
#undef STACK_SELECT_TYPE
#undef STACK_IS_KNOWN
#undef STACK_KIND
#undef STACK_IS_OBJECT
#undef STACK_IS_EQUATABLE
#undef STACK_IS_ANY
#undef STACK_IS_STRING
#undef STACK_TYPE_NAME
#undef STACK_MODULE_NAME

#undef STACK_IS_KNOWN_int8
#undef STACK_IS_KNOWN_int16
#undef STACK_IS_KNOWN_int32
#undef STACK_IS_KNOWN_int64
#undef STACK_IS_KNOWN_real32
#undef STACK_IS_KNOWN_real64
#undef STACK_IS_KNOWN_real128
#undef STACK_IS_KNOWN_complex32
#undef STACK_IS_KNOWN_complex64
#undef STACK_IS_KNOWN_complex128
#undef STACK_IS_KNOWN_logical
#undef STACK_IS_KNOWN_string
#undef STACK_IS_KNOWN_object
#undef STACK_IS_KNOWN_equatable
#undef STACK_IS_KNOWN_any
#undef STACK_TYPE_int8
#undef STACK_TYPE_int16
#undef STACK_TYPE_int32
#undef STACK_TYPE_int64
#undef STACK_TYPE_real32
#undef STACK_TYPE_real64
#undef STACK_TYPE_real128
#undef STACK_TYPE_complex32
#undef STACK_TYPE_complex64
#undef STACK_TYPE_complex128
#undef STACK_TYPE_logical
#undef STACK_TYPE_string
#undef STACK_TYPE_object
#undef STACK_TYPE_equatable
#undef STACK_TYPE_any

#undef STACK_KIND_int8
#undef STACK_KIND_int16
#undef STACK_KIND_int32
#undef STACK_KIND_int64
#undef STACK_KIND_real32
#undef STACK_KIND_real64
#undef STACK_KIND_real128
#undef STACK_KIND_complex32
#undef STACK_KIND_complex64
#undef STACK_KIND_complex128
#undef STACK_KIND_logical
#undef STACK_KIND_string
#undef STACK_KIND_object
#undef STACK_KIND_equatable
#undef STACK_KIND_any

#undef STACK_IS_OBJECT_int8
#undef STACK_IS_OBJECT_int16
#undef STACK_IS_OBJECT_int32
#undef STACK_IS_OBJECT_int64
#undef STACK_IS_OBJECT_real32
#undef STACK_IS_OBJECT_real64
#undef STACK_IS_OBJECT_real128
#undef STACK_IS_OBJECT_complex32
#undef STACK_IS_OBJECT_complex64
#undef STACK_IS_OBJECT_complex128
#undef STACK_IS_OBJECT_logical
#undef STACK_IS_OBJECT_string
#undef STACK_IS_OBJECT_object
#undef STACK_IS_OBJECT_equatable
#undef STACK_IS_OBJECT_any

#undef STACK_IS_EQUATABLE_int8
#undef STACK_IS_EQUATABLE_int16
#undef STACK_IS_EQUATABLE_int32
#undef STACK_IS_EQUATABLE_int64
#undef STACK_IS_EQUATABLE_real32
#undef STACK_IS_EQUATABLE_real64
#undef STACK_IS_EQUATABLE_real128
#undef STACK_IS_EQUATABLE_complex32
#undef STACK_IS_EQUATABLE_complex64
#undef STACK_IS_EQUATABLE_complex128
#undef STACK_IS_EQUATABLE_logical
#undef STACK_IS_EQUATABLE_string
#undef STACK_IS_EQUATABLE_object
#undef STACK_IS_EQUATABLE_equatable
#undef STACK_IS_EQUATABLE_any

#undef STACK_IS_ANY_int8
#undef STACK_IS_ANY_int16
#undef STACK_IS_ANY_int32
#undef STACK_IS_ANY_int64
#undef STACK_IS_ANY_real32
#undef STACK_IS_ANY_real64
#undef STACK_IS_ANY_real128
#undef STACK_IS_ANY_complex32
#undef STACK_IS_ANY_complex64
#undef STACK_IS_ANY_complex128
#undef STACK_IS_ANY_logical
#undef STACK_IS_ANY_string
#undef STACK_IS_ANY_object
#undef STACK_IS_ANY_equatable
#undef STACK_IS_ANY_any

#undef STACK_IS_STRING_int8
#undef STACK_IS_STRING_int16
#undef STACK_IS_STRING_int32
#undef STACK_IS_STRING_int64
#undef STACK_IS_STRING_real32
#undef STACK_IS_STRING_real64
#undef STACK_IS_STRING_real128
#undef STACK_IS_STRING_complex32
#undef STACK_IS_STRING_complex64
#undef STACK_IS_STRING_complex128
#undef STACK_IS_STRING_logical
#undef STACK_IS_STRING_string
#undef STACK_IS_STRING_object
#undef STACK_IS_STRING_equatable
#undef STACK_IS_STRING_any
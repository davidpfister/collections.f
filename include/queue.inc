/*
 * collections_queue.inc
 *
 * Generate one concrete queue implementation.
 *
 * Usage:
 *
 * #define T int32
 * #include "queue.inc"
 * #undef T
 *
 * #define T real64
 * #include "queue.inc"
 * #undef T
 *
 * #define T string
 * #include "queue.inc"
 * #undef T
 *
 * #define T object
 * #include "queue.inc"
 * #undef T
 *
 * #define T equatable
 * #include "queue.inc"
 * #undef T
 *
 * #define T any
 * #include "queue.inc"
 * #undef T
 *
 * Or for a custom derived type (stored by value):
 *
 * #define T my_type
 * #define QUEUE_MODULE_TYPE my_type_m
 * #include "queue.inc"
 * #undef QUEUE_MODULE_TYPE
 * #undef T
 */
#ifndef T
#error "T must be defined before including queue.inc"
#endif
#include "macro.inc"
/*
 * ============================================================================
 * TYPE
 * ============================================================================
 */
#define QUEUE_TYPE_int8          integer(i1)
#define QUEUE_TYPE_int16         integer(i2)
#define QUEUE_TYPE_int32         integer(i4)
#define QUEUE_TYPE_int64         integer(i8)
#define QUEUE_TYPE_real32        real(r4)
#define QUEUE_TYPE_real64        real(r8)
#define QUEUE_TYPE_real128       real(r16)
#define QUEUE_TYPE_complex32     complex(r4)
#define QUEUE_TYPE_complex64     complex(r8)
#define QUEUE_TYPE_complex128    complex(r16)
#define QUEUE_TYPE_logical       logical
#define QUEUE_TYPE_string        character(:)
#define QUEUE_TYPE_object        class(object)
#define QUEUE_TYPE_equatable     class(equatable)
#define QUEUE_TYPE_any           class(*)
/*
 * ============================================================================
 * KIND
 * ============================================================================
 */
#define QUEUE_KIND_int8          i1
#define QUEUE_KIND_int16         i2
#define QUEUE_KIND_int32         i4
#define QUEUE_KIND_int64         i8
#define QUEUE_KIND_real32        r4
#define QUEUE_KIND_real64        r8
#define QUEUE_KIND_real128       r16
#define QUEUE_KIND_complex32     r4
#define QUEUE_KIND_complex64     r8
#define QUEUE_KIND_complex128    r16
#define QUEUE_KIND_logical
#define QUEUE_KIND_string
#define QUEUE_KIND_object
#define QUEUE_KIND_equatable
#define QUEUE_KIND_any
/*
 * ============================================================================
 * DISPATCH
 * ============================================================================
 */
#define QUEUE_IS_OBJECT_int8       0
#define QUEUE_IS_OBJECT_int16      0
#define QUEUE_IS_OBJECT_int32      0
#define QUEUE_IS_OBJECT_int64      0
#define QUEUE_IS_OBJECT_real32     0
#define QUEUE_IS_OBJECT_real64     0
#define QUEUE_IS_OBJECT_real128    0
#define QUEUE_IS_OBJECT_complex32  0
#define QUEUE_IS_OBJECT_complex64  0
#define QUEUE_IS_OBJECT_complex128 0
#define QUEUE_IS_OBJECT_logical    0
#define QUEUE_IS_OBJECT_string     0
#define QUEUE_IS_OBJECT_object     1
#define QUEUE_IS_OBJECT_equatable  0
#define QUEUE_IS_OBJECT_any        0
#define QUEUE_IS_EQUATABLE_int8       0
#define QUEUE_IS_EQUATABLE_int16      0
#define QUEUE_IS_EQUATABLE_int32      0
#define QUEUE_IS_EQUATABLE_int64      0
#define QUEUE_IS_EQUATABLE_real32     0
#define QUEUE_IS_EQUATABLE_real64     0
#define QUEUE_IS_EQUATABLE_real128    0
#define QUEUE_IS_EQUATABLE_complex32  0
#define QUEUE_IS_EQUATABLE_complex64  0
#define QUEUE_IS_EQUATABLE_complex128 0
#define QUEUE_IS_EQUATABLE_logical    0
#define QUEUE_IS_EQUATABLE_string     0
#define QUEUE_IS_EQUATABLE_object     0
#define QUEUE_IS_EQUATABLE_equatable  1
#define QUEUE_IS_EQUATABLE_any        0
#define QUEUE_IS_ANY_int8       0
#define QUEUE_IS_ANY_int16      0
#define QUEUE_IS_ANY_int32      0
#define QUEUE_IS_ANY_int64      0
#define QUEUE_IS_ANY_real32     0
#define QUEUE_IS_ANY_real64     0
#define QUEUE_IS_ANY_real128    0
#define QUEUE_IS_ANY_complex32  0
#define QUEUE_IS_ANY_complex64  0
#define QUEUE_IS_ANY_complex128 0
#define QUEUE_IS_ANY_logical    0
#define QUEUE_IS_ANY_string     0
#define QUEUE_IS_ANY_object     0
#define QUEUE_IS_ANY_equatable  0
#define QUEUE_IS_ANY_any        1
#define QUEUE_IS_STRING_int8       0
#define QUEUE_IS_STRING_int16      0
#define QUEUE_IS_STRING_int32      0
#define QUEUE_IS_STRING_int64      0
#define QUEUE_IS_STRING_real32     0
#define QUEUE_IS_STRING_real64     0
#define QUEUE_IS_STRING_real128    0
#define QUEUE_IS_STRING_complex32  0
#define QUEUE_IS_STRING_complex64  0
#define QUEUE_IS_STRING_complex128 0
#define QUEUE_IS_STRING_logical    0
#define QUEUE_IS_STRING_string     1
#define QUEUE_IS_STRING_object     0
#define QUEUE_IS_STRING_equatable  0
#define QUEUE_IS_STRING_any        0
/*
 * ============================================================================
 * HELPERS
 * ============================================================================
 */
/* Known type tokens; anything else is treated as a derived type name */
#define QUEUE_IS_KNOWN_int8 1
#define QUEUE_IS_KNOWN_int16 1
#define QUEUE_IS_KNOWN_int32 1
#define QUEUE_IS_KNOWN_int64 1
#define QUEUE_IS_KNOWN_real32 1
#define QUEUE_IS_KNOWN_real64 1
#define QUEUE_IS_KNOWN_real128 1
#define QUEUE_IS_KNOWN_complex32 1
#define QUEUE_IS_KNOWN_complex64 1
#define QUEUE_IS_KNOWN_complex128 1
#define QUEUE_IS_KNOWN_logical 1
#define QUEUE_IS_KNOWN_string 1
#define QUEUE_IS_KNOWN_object 1
#define QUEUE_IS_KNOWN_equatable 1
#define QUEUE_IS_KNOWN_any 1
#define QUEUE_IS_KNOWN(T)        MACRO_CAT2(QUEUE_IS_KNOWN_,T)
#if QUEUE_IS_KNOWN(T) == 1
#define QUEUE_TYPE(T)             MACRO_CAT2(QUEUE_TYPE_,T)
#define QUEUE_SELECT_TYPE(T)      QUEUE_TYPE(T)
#define QUEUE_KIND(T)             MACRO_CAT2(QUEUE_KIND_,T)
#else
#define QUEUE_TYPE(T)             type(T)
#define QUEUE_SELECT_TYPE(T)      T
#define QUEUE_KIND(T)
#endif
#define QUEUE_IS_OBJECT(T)        MACRO_CAT2(QUEUE_IS_OBJECT_,T)
#define QUEUE_IS_EQUATABLE(T)     MACRO_CAT2(QUEUE_IS_EQUATABLE_,T)
#define QUEUE_IS_ANY(T)           MACRO_CAT2(QUEUE_IS_ANY_,T)
#define QUEUE_IS_STRING(T)        MACRO_CAT2(QUEUE_IS_STRING_,T)
#define QUEUE_TYPE_NAME(T)        MACRO_CAT2(queue_,T)
#define QUEUE_MODULE_NAME(T)      MACRO_CAT2(collections_queue_,T)

module QUEUE_MODULE_NAME(T)
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable
#ifdef QUEUE_MODULE_TYPE
	use QUEUE_MODULE_TYPE, only: T
#endif

	implicit none; private

	public :: iterator, &
			enqueue, &
			dequeue, &
			peek, &
			clear, &
			size, &
			is_empty, &
			capacity, &
			get_iterator
	
#if QUEUE_IS_OBJECT(T) == 1 || QUEUE_IS_EQUATABLE(T) == 1 || QUEUE_IS_ANY(T) == 1 || QUEUE_IS_STRING(T) == 1
	type, private :: QUEUE_TYPE_NAME(T)_item
		QUEUE_TYPE(T), allocatable :: value
	end type
#endif
	type, extends(iterator), public :: QUEUE_TYPE_NAME(T)_iterator
	private
		class(QUEUE_TYPE_NAME(T)), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => QUEUE_TYPE_NAME(T)_iterator_move_next
		procedure, pass(this), public :: reset     => QUEUE_TYPE_NAME(T)_iterator_reset
		procedure, pass(lhs), private :: assign => QUEUE_TYPE_NAME(T)_iterator_assign
		generic :: assignment(=) => assign
		final :: QUEUE_TYPE_NAME(T)_iterator_finalize
	end type

	type, extends(iterable), public :: QUEUE_TYPE_NAME(T)
	private
#if QUEUE_IS_OBJECT(T) == 1 || QUEUE_IS_EQUATABLE(T) == 1 || QUEUE_IS_ANY(T) == 1 || QUEUE_IS_STRING(T) == 1
		type(QUEUE_TYPE_NAME(T)_item), allocatable :: items(:)
#else
		QUEUE_TYPE(T), allocatable :: items(:)
#endif
		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => QUEUE_TYPE_NAME(T)_enqueue
		procedure, pass(this), public :: dequeue     => QUEUE_TYPE_NAME(T)_dequeue
		procedure, pass(this), public :: peek        => QUEUE_TYPE_NAME(T)_peek
		procedure, pass(this), public :: clear       => QUEUE_TYPE_NAME(T)_clear
		procedure, pass(this), public :: size        => QUEUE_TYPE_NAME(T)_size
		procedure, pass(this), public :: is_empty    => QUEUE_TYPE_NAME(T)_is_empty
		procedure, pass(this), public :: capacity    => QUEUE_TYPE_NAME(T)_capacity
		procedure, pass(this), public :: get_iterator => QUEUE_TYPE_NAME(T)_get_iterator
		final :: QUEUE_TYPE_NAME(T)_finalize
	end type
	
	interface enqueue
		module procedure :: QUEUE_TYPE_NAME(T)_enqueue
	end interface 
	
	interface dequeue
		module procedure :: QUEUE_TYPE_NAME(T)_dequeue
	end interface
	
	interface peek
		module procedure :: QUEUE_TYPE_NAME(T)_peek
	end interface
	
	interface clear
		module procedure :: QUEUE_TYPE_NAME(T)_clear
	end interface
	
	interface size
		module procedure :: QUEUE_TYPE_NAME(T)_size
	end interface
	
	interface is_empty
		module procedure :: QUEUE_TYPE_NAME(T)_is_empty
	end interface
	
	interface capacity
		module procedure :: QUEUE_TYPE_NAME(T)_capacity
	end interface
	
	interface get_iterator
		module procedure :: QUEUE_TYPE_NAME(T)_get_iterator
	end interface

	interface QUEUE_TYPE_NAME(T)
		module procedure :: QUEUE_TYPE_NAME(T)_from_array
		module procedure :: QUEUE_TYPE_NAME(T)_from_iterable
	end interface

contains

	function QUEUE_TYPE_NAME(T)_from_array(values) result(this)
#if QUEUE_IS_STRING(T) == 1
		character(*), intent(in) :: values(:)
#else
		QUEUE_TYPE(T), intent(in) :: values(:)
#endif
		type(QUEUE_TYPE_NAME(T)) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function


	function QUEUE_TYPE_NAME(T)_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(QUEUE_TYPE_NAME(T)) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())
#if QUEUE_IS_OBJECT(T) == 1
			select type (value => it%current)
			class is (object)
				call this%enqueue(value)
			class default
				error stop macro_stringify(QUEUE_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#elif QUEUE_IS_EQUATABLE(T) == 1
			select type (value => it%current)
			class is (equatable)
				call this%enqueue(value)
			class default
				error stop macro_stringify(QUEUE_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#elif QUEUE_IS_ANY(T) == 1
			call this%enqueue(it%current)
#elif QUEUE_IS_STRING(T) == 1
			select type (value => it%current)
			type is (character(*))
				call this%enqueue(value)
			class default
				error stop macro_stringify(QUEUE_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#else
			select type (value => it%current)
			type is (QUEUE_SELECT_TYPE(T))
				call this%enqueue(value)
			class default
				error stop macro_stringify(QUEUE_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#endif
		end do
	end function

	subroutine QUEUE_TYPE_NAME(T)_enqueue(this,value)
		class(QUEUE_TYPE_NAME(T)), intent(inout) :: this
#if QUEUE_IS_STRING(T) == 1
		character(*), intent(in) :: value
#else
		QUEUE_TYPE(T), intent(in) :: value
#endif
		!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call QUEUE_TYPE_NAME(T)_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)
#if QUEUE_IS_OBJECT(T) == 1 || QUEUE_IS_EQUATABLE(T) == 1 || QUEUE_IS_ANY(T) == 1 || QUEUE_IS_STRING(T) == 1
		allocate(this%items(position)%value, source=value)
#else
		this%items(position) = value
#endif
		this%used = this%used + 1

	end subroutine

	function QUEUE_TYPE_NAME(T)_dequeue(this) result(value)
		class(QUEUE_TYPE_NAME(T)), intent(inout) :: this
#if QUEUE_IS_OBJECT(T) == 1 || QUEUE_IS_EQUATABLE(T) == 1 || QUEUE_IS_ANY(T) == 1 || QUEUE_IS_STRING(T) == 1
		QUEUE_TYPE(T), allocatable :: value
#else
		QUEUE_TYPE(T) :: value
#endif
		!private
		integer :: capacity

		if (this%used == 0) then
			error stop macro_stringify(QUEUE_TYPE_NAME(T)) // ": queue is empty"
		end if
#if QUEUE_IS_OBJECT(T) == 1 || QUEUE_IS_EQUATABLE(T) == 1 || QUEUE_IS_STRING(T) == 1
		call move_alloc(this%items(this%head)%value, value)
#elif QUEUE_IS_ANY(T) == 1
		if (allocated(this%items(this%head)%value)) then
			select type (v => this%items(this%head)%value)
            type is (character(*))
                allocate(value, source = v)
                deallocate(this%items(this%head)%value)
            class default
                call move_alloc(this%items(this%head)%value, value)
            end select
		end if
#else
		value = this%items(this%head)
#endif

		capacity = size(this%items)

		if (this%used == 1) then
			this%head = 1
		else
			this%head = 1 + mod(this%head,capacity)
		end if

		this%used = this%used - 1

	end function

	function QUEUE_TYPE_NAME(T)_peek(this) result(value)
		class(QUEUE_TYPE_NAME(T)), intent(in) :: this
#if QUEUE_IS_OBJECT(T) == 1 || QUEUE_IS_EQUATABLE(T) == 1 || QUEUE_IS_ANY(T) == 1 || QUEUE_IS_STRING(T) == 1
		QUEUE_TYPE(T), allocatable :: value
#else
		QUEUE_TYPE(T) :: value
#endif

		if (this%used == 0) then
			error stop macro_stringify(QUEUE_TYPE_NAME(T)) // ": queue is empty"
		end if
#if QUEUE_IS_OBJECT(T) == 1 || QUEUE_IS_EQUATABLE(T) == 1 || QUEUE_IS_ANY(T) == 1 || QUEUE_IS_STRING(T) == 1
		! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(this%head)%value)
			allocate(value, source=item)
		end associate
#else
		value = this%items(this%head)
#endif

	end function

	subroutine QUEUE_TYPE_NAME(T)_clear(this)
		class(QUEUE_TYPE_NAME(T)), intent(inout) :: this
#if QUEUE_IS_OBJECT(T) == 1 || QUEUE_IS_EQUATABLE(T) == 1 || QUEUE_IS_ANY(T) == 1 || QUEUE_IS_STRING(T) == 1
		!private
		integer :: i
		integer :: position
		integer :: capacity

		if (.not. allocated(this%items)) return

		capacity = size(this%items)
		do i = 1,this%used
			position = 1 + mod(this%head - 1 + i - 1,capacity)
			if (allocated(this%items(position)%value)) then
				deallocate(this%items(position)%value)
			end if
		end do
#endif
		this%head = 1
		this%used = 0

	end subroutine

	pure integer function QUEUE_TYPE_NAME(T)_size(this)
		class(QUEUE_TYPE_NAME(T)), intent(in) :: this

		QUEUE_TYPE_NAME(T)_size = this%used
	end function

	pure logical function QUEUE_TYPE_NAME(T)_is_empty(this)
		class(QUEUE_TYPE_NAME(T)), intent(in) :: this

		QUEUE_TYPE_NAME(T)_is_empty = this%used == 0
	end function

	pure integer function QUEUE_TYPE_NAME(T)_capacity(this)
		class(QUEUE_TYPE_NAME(T)), intent(in) :: this

		if (allocated(this%items)) then
			QUEUE_TYPE_NAME(T)_capacity = size(this%items)
		else
			QUEUE_TYPE_NAME(T)_capacity = 0
		end if
	end function

	subroutine QUEUE_TYPE_NAME(T)_grow(this)
		class(QUEUE_TYPE_NAME(T)), intent(inout) :: this
		!private
#if QUEUE_IS_OBJECT(T) == 1 || QUEUE_IS_EQUATABLE(T) == 1 || QUEUE_IS_ANY(T) == 1 || QUEUE_IS_STRING(T) == 1
		type(QUEUE_TYPE_NAME(T)_item), allocatable :: old(:)
#else
		QUEUE_TYPE(T), allocatable :: old(:)
#endif
		
		integer :: i, position, new_capacity, old_capacity

		call move_alloc(this%items,old)

		old_capacity = size(old)
		new_capacity = max(8,2*old_capacity)

		allocate(this%items(new_capacity))

		do i = 1,this%used
			position = 1 + mod(this%head - 1 + i - 1,old_capacity)
#if QUEUE_IS_OBJECT(T) == 1 || QUEUE_IS_EQUATABLE(T) == 1 || QUEUE_IS_ANY(T) == 1 || QUEUE_IS_STRING(T) == 1
			call move_alloc(old(position)%value, this%items(i)%value)
#else
			this%items(i) = old(position)
#endif
		end do

		this%head = 1

	end subroutine

	function QUEUE_TYPE_NAME(T)_get_iterator(this) result(it)
		class(QUEUE_TYPE_NAME(T)), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(QUEUE_TYPE_NAME(T)_iterator :: it)
		select type(it)
		type is (QUEUE_TYPE_NAME(T)_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function QUEUE_TYPE_NAME(T)_iterator_move_next(this)
		class(QUEUE_TYPE_NAME(T)_iterator), target, intent(inout) :: this
		!private
		integer :: capacity

		QUEUE_TYPE_NAME(T)_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)
#if QUEUE_IS_OBJECT(T) == 1 || QUEUE_IS_EQUATABLE(T) == 1 || QUEUE_IS_ANY(T) == 1 || QUEUE_IS_STRING(T) == 1
		this%current => this%queue%items(this%index)%value
#else
		this%current => this%queue%items(this%index)
#endif

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		QUEUE_TYPE_NAME(T)_iterator_move_next = .true.
	end function

	subroutine QUEUE_TYPE_NAME(T)_iterator_reset(this)
		class(QUEUE_TYPE_NAME(T)_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine QUEUE_TYPE_NAME(T)_iterator_assign(lhs,rhs)
		class(QUEUE_TYPE_NAME(T)_iterator), intent(out) :: lhs
		type(QUEUE_TYPE_NAME(T)_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine QUEUE_TYPE_NAME(T)_iterator_finalize(this)
		type(QUEUE_TYPE_NAME(T)_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine QUEUE_TYPE_NAME(T)_finalize(this)
		type(QUEUE_TYPE_NAME(T)), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module
/*
 * ============================================================================
 * Cleanup
 * ============================================================================
 */
#undef QUEUE_TYPE
#undef QUEUE_SELECT_TYPE
#undef QUEUE_IS_KNOWN
#undef QUEUE_KIND
#undef QUEUE_IS_OBJECT
#undef QUEUE_IS_EQUATABLE
#undef QUEUE_IS_ANY
#undef QUEUE_IS_STRING
#undef QUEUE_TYPE_NAME
#undef QUEUE_MODULE_NAME

#undef QUEUE_IS_KNOWN_int8
#undef QUEUE_IS_KNOWN_int16
#undef QUEUE_IS_KNOWN_int32
#undef QUEUE_IS_KNOWN_int64
#undef QUEUE_IS_KNOWN_real32
#undef QUEUE_IS_KNOWN_real64
#undef QUEUE_IS_KNOWN_real128
#undef QUEUE_IS_KNOWN_complex32
#undef QUEUE_IS_KNOWN_complex64
#undef QUEUE_IS_KNOWN_complex128
#undef QUEUE_IS_KNOWN_logical
#undef QUEUE_IS_KNOWN_string
#undef QUEUE_IS_KNOWN_object
#undef QUEUE_IS_KNOWN_equatable
#undef QUEUE_IS_KNOWN_any
#undef QUEUE_TYPE_int8
#undef QUEUE_TYPE_int16
#undef QUEUE_TYPE_int32
#undef QUEUE_TYPE_int64
#undef QUEUE_TYPE_real32
#undef QUEUE_TYPE_real64
#undef QUEUE_TYPE_real128
#undef QUEUE_TYPE_complex32
#undef QUEUE_TYPE_complex64
#undef QUEUE_TYPE_complex128
#undef QUEUE_TYPE_logical
#undef QUEUE_TYPE_string
#undef QUEUE_TYPE_object
#undef QUEUE_TYPE_equatable
#undef QUEUE_TYPE_any

#undef QUEUE_KIND_int8
#undef QUEUE_KIND_int16
#undef QUEUE_KIND_int32
#undef QUEUE_KIND_int64
#undef QUEUE_KIND_real32
#undef QUEUE_KIND_real64
#undef QUEUE_KIND_real128
#undef QUEUE_KIND_complex32
#undef QUEUE_KIND_complex64
#undef QUEUE_KIND_complex128
#undef QUEUE_KIND_logical
#undef QUEUE_KIND_string
#undef QUEUE_KIND_object
#undef QUEUE_KIND_equatable
#undef QUEUE_KIND_any

#undef QUEUE_IS_OBJECT_int8
#undef QUEUE_IS_OBJECT_int16
#undef QUEUE_IS_OBJECT_int32
#undef QUEUE_IS_OBJECT_int64
#undef QUEUE_IS_OBJECT_real32
#undef QUEUE_IS_OBJECT_real64
#undef QUEUE_IS_OBJECT_real128
#undef QUEUE_IS_OBJECT_complex32
#undef QUEUE_IS_OBJECT_complex64
#undef QUEUE_IS_OBJECT_complex128
#undef QUEUE_IS_OBJECT_logical
#undef QUEUE_IS_OBJECT_string
#undef QUEUE_IS_OBJECT_object
#undef QUEUE_IS_OBJECT_equatable
#undef QUEUE_IS_OBJECT_any

#undef QUEUE_IS_EQUATABLE_int8
#undef QUEUE_IS_EQUATABLE_int16
#undef QUEUE_IS_EQUATABLE_int32
#undef QUEUE_IS_EQUATABLE_int64
#undef QUEUE_IS_EQUATABLE_real32
#undef QUEUE_IS_EQUATABLE_real64
#undef QUEUE_IS_EQUATABLE_real128
#undef QUEUE_IS_EQUATABLE_complex32
#undef QUEUE_IS_EQUATABLE_complex64
#undef QUEUE_IS_EQUATABLE_complex128
#undef QUEUE_IS_EQUATABLE_logical
#undef QUEUE_IS_EQUATABLE_string
#undef QUEUE_IS_EQUATABLE_object
#undef QUEUE_IS_EQUATABLE_equatable
#undef QUEUE_IS_EQUATABLE_any

#undef QUEUE_IS_ANY_int8
#undef QUEUE_IS_ANY_int16
#undef QUEUE_IS_ANY_int32
#undef QUEUE_IS_ANY_int64
#undef QUEUE_IS_ANY_real32
#undef QUEUE_IS_ANY_real64
#undef QUEUE_IS_ANY_real128
#undef QUEUE_IS_ANY_complex32
#undef QUEUE_IS_ANY_complex64
#undef QUEUE_IS_ANY_complex128
#undef QUEUE_IS_ANY_logical
#undef QUEUE_IS_ANY_string
#undef QUEUE_IS_ANY_object
#undef QUEUE_IS_ANY_equatable
#undef QUEUE_IS_ANY_any

#undef QUEUE_IS_STRING_int8
#undef QUEUE_IS_STRING_int16
#undef QUEUE_IS_STRING_int32
#undef QUEUE_IS_STRING_int64
#undef QUEUE_IS_STRING_real32
#undef QUEUE_IS_STRING_real64
#undef QUEUE_IS_STRING_real128
#undef QUEUE_IS_STRING_complex32
#undef QUEUE_IS_STRING_complex64
#undef QUEUE_IS_STRING_complex128
#undef QUEUE_IS_STRING_logical
#undef QUEUE_IS_STRING_string
#undef QUEUE_IS_STRING_object
#undef QUEUE_IS_STRING_equatable
#undef QUEUE_IS_STRING_any
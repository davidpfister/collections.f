/*
 * set.inc
 *
 * Generate one concrete hash set implementation.
 *
 * Usage:
 *
 * #define T int32
 * #include "set.inc"
 * #undef T
 *
 * #define T string
 * #include "set.inc"
 * #undef T
 *
 * #define T object
 * #include "set.inc"
 * #undef T
 *
 * Or for a custom derived type (stored by value, must provide operator(==)):
 *
 * #define T my_type
 * #define SET_MODULE_TYPE my_type_m
 * #include "set.inc"
 * #undef SET_MODULE_TYPE
 * #undef T
 */

#ifndef T
#error "T must be defined before including set.inc"
#endif

#include "macro.inc"

/*
 * ============================================================================
 * TYPE
 * ============================================================================
 */
#define SET_TYPE_int8          integer(i1)
#define SET_TYPE_int16         integer(i2)
#define SET_TYPE_int32         integer(i4)
#define SET_TYPE_int64         integer(i8)
#define SET_TYPE_real32        real(r4)
#define SET_TYPE_real64        real(r8)
#define SET_TYPE_real128       real(r16)
#define SET_TYPE_complex32     complex(r4)
#define SET_TYPE_complex64     complex(r8)
#define SET_TYPE_complex128    complex(r16)
#define SET_TYPE_logical       logical
#define SET_TYPE_string        character(:)
#define SET_TYPE_object        class(object)
#define SET_TYPE_equatable     class(equatable)
#define SET_TYPE_any           class(*)
/*
 * ============================================================================
 * DUMMY TYPE
 * ============================================================================
 */
#define SET_DUMMY_int8         integer(i1)
#define SET_DUMMY_int16        integer(i2)
#define SET_DUMMY_int32        integer(i4)
#define SET_DUMMY_int64        integer(i8)
#define SET_DUMMY_real32       real(r4)
#define SET_DUMMY_real64       real(r8)
#define SET_DUMMY_real128      real(r16)
#define SET_DUMMY_complex32    complex(r4)
#define SET_DUMMY_complex64    complex(r8)
#define SET_DUMMY_complex128   complex(r16)
#define SET_DUMMY_logical      logical
#define SET_DUMMY_string       character(*)
#define SET_DUMMY_object       class(object)
#define SET_DUMMY_equatable    class(equatable)
#define SET_DUMMY_any          class(*)
/*
 * ============================================================================
 * COMPONENT
 * ============================================================================
 */
#define SET_COMPONENT_int8          integer(i1)
#define SET_COMPONENT_int16         integer(i2)
#define SET_COMPONENT_int32         integer(i4)
#define SET_COMPONENT_int64         integer(i8)
#define SET_COMPONENT_real32        real(r4)
#define SET_COMPONENT_real64        real(r8)
#define SET_COMPONENT_real128       real(r16)
#define SET_COMPONENT_complex32     complex(r4)
#define SET_COMPONENT_complex64     complex(r8)
#define SET_COMPONENT_complex128    complex(r16)
#define SET_COMPONENT_logical       logical
#define SET_COMPONENT_string        character(:), allocatable
#define SET_COMPONENT_object        class(object), allocatable
#define SET_COMPONENT_equatable     class(equatable), allocatable
#define SET_COMPONENT_any           class(*), allocatable
/*
 * ============================================================================
 * DISPATCH
 * ============================================================================
 */
#define SET_IS_STRING_int8          0
#define SET_IS_STRING_int16         0
#define SET_IS_STRING_int32         0
#define SET_IS_STRING_int64         0
#define SET_IS_STRING_real32        0
#define SET_IS_STRING_real64        0
#define SET_IS_STRING_real128       0
#define SET_IS_STRING_complex32     0
#define SET_IS_STRING_complex64     0
#define SET_IS_STRING_complex128    0
#define SET_IS_STRING_logical       0
#define SET_IS_STRING_string        1
#define SET_IS_STRING_object        0
#define SET_IS_STRING_equatable     0
#define SET_IS_STRING_any           0
#define SET_IS_OBJECT_int8          0
#define SET_IS_OBJECT_int16         0
#define SET_IS_OBJECT_int32         0
#define SET_IS_OBJECT_int64         0
#define SET_IS_OBJECT_real32        0
#define SET_IS_OBJECT_real64        0
#define SET_IS_OBJECT_real128       0
#define SET_IS_OBJECT_complex32     0
#define SET_IS_OBJECT_complex64     0
#define SET_IS_OBJECT_complex128    0
#define SET_IS_OBJECT_logical       0
#define SET_IS_OBJECT_string        0
#define SET_IS_OBJECT_object        1
#define SET_IS_OBJECT_equatable     0
#define SET_IS_OBJECT_any           0
#define SET_IS_EQUATABLE_int8       0
#define SET_IS_EQUATABLE_int16      0
#define SET_IS_EQUATABLE_int32      0
#define SET_IS_EQUATABLE_int64      0
#define SET_IS_EQUATABLE_real32     0
#define SET_IS_EQUATABLE_real64     0
#define SET_IS_EQUATABLE_real128    0
#define SET_IS_EQUATABLE_complex32  0
#define SET_IS_EQUATABLE_complex64  0
#define SET_IS_EQUATABLE_complex128 0
#define SET_IS_EQUATABLE_logical    0
#define SET_IS_EQUATABLE_string     0
#define SET_IS_EQUATABLE_object     0
#define SET_IS_EQUATABLE_equatable  1
#define SET_IS_EQUATABLE_any        0
#define SET_IS_ANY_int8             0
#define SET_IS_ANY_int16            0
#define SET_IS_ANY_int32            0
#define SET_IS_ANY_int64            0
#define SET_IS_ANY_real32           0
#define SET_IS_ANY_real64           0
#define SET_IS_ANY_real128          0
#define SET_IS_ANY_complex32        0
#define SET_IS_ANY_complex64        0
#define SET_IS_ANY_complex128       0
#define SET_IS_ANY_logical          0
#define SET_IS_ANY_string           0
#define SET_IS_ANY_object           0
#define SET_IS_ANY_equatable        0
#define SET_IS_ANY_any              1
/*
 * ============================================================================
 * EQUALITY DISPATCH
 * ============================================================================
 *
 * `any` cannot use intrinsic ==, so it uses the generic .equals. operator.
 *
 * object and equatable provide == through equatable.
 */
#define SET_USE_EQUALS_int8          0
#define SET_USE_EQUALS_int16         0
#define SET_USE_EQUALS_int32         0
#define SET_USE_EQUALS_int64         0
#define SET_USE_EQUALS_real32        0
#define SET_USE_EQUALS_real64        0
#define SET_USE_EQUALS_real128       0
#define SET_USE_EQUALS_complex32     0
#define SET_USE_EQUALS_complex64     0
#define SET_USE_EQUALS_complex128    0
#define SET_USE_EQUALS_logical       2
#define SET_USE_EQUALS_string        0
#define SET_USE_EQUALS_object        0
#define SET_USE_EQUALS_equatable     0
#define SET_USE_EQUALS_any           1
/*
 * ============================================================================
 * HELPERS
 * ============================================================================
 */
/* Known type tokens; anything else is treated as a derived type name */
#define SET_IS_KNOWN_int8 1
#define SET_IS_KNOWN_int16 1
#define SET_IS_KNOWN_int32 1
#define SET_IS_KNOWN_int64 1
#define SET_IS_KNOWN_real32 1
#define SET_IS_KNOWN_real64 1
#define SET_IS_KNOWN_real128 1
#define SET_IS_KNOWN_complex32 1
#define SET_IS_KNOWN_complex64 1
#define SET_IS_KNOWN_complex128 1
#define SET_IS_KNOWN_logical 1
#define SET_IS_KNOWN_string 1
#define SET_IS_KNOWN_object 1
#define SET_IS_KNOWN_equatable 1
#define SET_IS_KNOWN_any 1
#define SET_IS_KNOWN(X)         MACRO_CAT2(SET_IS_KNOWN_,X)
#if SET_IS_KNOWN(T) == 1
#define SET_TYPE(X)             MACRO_CAT2(SET_TYPE_,X)
#define SET_SELECT_TYPE(X)      SET_TYPE(X)
#define SET_DUMMY(X)            MACRO_CAT2(SET_DUMMY_,X)
#define SET_COMPONENT(X)       MACRO_CAT2(SET_COMPONENT_,X)
#else
/*
 * Custom derived types are stored by value. They must provide operator(==)
 * (type-bound, or inherited from equatable). Hashing uses get_hash() when the
 * type extends object, and the raw storage bytes otherwise.
 */
#define SET_TYPE(X)             type(X)
#define SET_SELECT_TYPE(X)      X
#define SET_DUMMY(X)            type(X)
#define SET_COMPONENT(X)       type(X)
#endif
#define SET_IS_STRING(X)       MACRO_CAT2(SET_IS_STRING_,X)
#define SET_IS_OBJECT(X)       MACRO_CAT2(SET_IS_OBJECT_,X)
#define SET_IS_EQUATABLE(X)    MACRO_CAT2(SET_IS_EQUATABLE_,X)
#define SET_IS_ANY(X)          MACRO_CAT2(SET_IS_ANY_,X)
#define SET_USE_EQUALS(X)      MACRO_CAT2(SET_USE_EQUALS_,X)
#define SET_TYPE_NAME(X)       MACRO_CAT2(set_,X)
#define SET_MODULE_NAME(X)     MACRO_CAT2(collections_set_,X)

module SET_MODULE_NAME(T)
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable
#if SET_IS_KNOWN(T) == 0
	use collections_object, only : object_hash => hash
#endif
#ifdef SET_MODULE_TYPE
	use SET_MODULE_TYPE, only: T
#endif

	implicit none; private

	public :: iterator, &
			add, &
			remove, &
			contains, &
			clear, &
			size, &
			is_empty, &
			capacity, &
			get_iterator

	type, private :: SET_TYPE_NAME(T)_item
		SET_COMPONENT(T) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: SET_TYPE_NAME(T)_iterator
	private
		class(SET_TYPE_NAME(T)), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => SET_TYPE_NAME(T)_iterator_move_next
		procedure, pass(this), public :: reset => SET_TYPE_NAME(T)_iterator_reset
		procedure, pass(lhs), private :: assign => SET_TYPE_NAME(T)_iterator_assign
		generic :: assignment(=) => assign
		final :: SET_TYPE_NAME(T)_iterator_finalize
	end type

	type, extends(iterable), public :: SET_TYPE_NAME(T)
	private
		type(SET_TYPE_NAME(T)_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => SET_TYPE_NAME(T)_add
		procedure, pass(this), public :: remove => SET_TYPE_NAME(T)_remove
		procedure, pass(this), public :: contains => SET_TYPE_NAME(T)_contains
		procedure, pass(this), public :: clear => SET_TYPE_NAME(T)_clear
		procedure, pass(this), public :: size => SET_TYPE_NAME(T)_size
		procedure, pass(this), public :: is_empty => SET_TYPE_NAME(T)_is_empty
		procedure, pass(this), public :: capacity => SET_TYPE_NAME(T)_capacity
		procedure, pass(this), public :: get_iterator => SET_TYPE_NAME(T)_get_iterator
		final :: SET_TYPE_NAME(T)_finalize
	end type
	
	interface add
		module procedure :: SET_TYPE_NAME(T)_add
	end interface
	
	interface remove
		module procedure :: SET_TYPE_NAME(T)_remove
	end interface
	
	interface contains
		module procedure :: SET_TYPE_NAME(T)_contains
	end interface
	
	interface clear
		module procedure :: SET_TYPE_NAME(T)_clear
	end interface
	
	interface size
		module procedure :: SET_TYPE_NAME(T)_size
	end interface
	
	interface is_empty
		module procedure :: SET_TYPE_NAME(T)_is_empty
	end interface
	
	interface capacity
		module procedure :: SET_TYPE_NAME(T)_capacity
	end interface
	
	interface get_iterator
		module procedure :: SET_TYPE_NAME(T)_get_iterator
	end interface

	interface SET_TYPE_NAME(T)
		module procedure :: SET_TYPE_NAME(T)_from_array
		module procedure :: SET_TYPE_NAME(T)_from_iterable
	end interface
	
contains

	function SET_TYPE_NAME(T)_from_array(values) result(this)
#if SET_IS_STRING(T) == 1
		character(*), intent(in) :: values(:)
#else
		SET_TYPE(T), intent(in) :: values(:)
#endif
		type(SET_TYPE_NAME(T)) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function


	function SET_TYPE_NAME(T)_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(SET_TYPE_NAME(T)) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())
#if SET_IS_OBJECT(T) == 1
			select type (value => it%current)
			class is (object)
				call this%add(value)
			class default
				error stop macro_stringify(SET_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#elif SET_IS_EQUATABLE(T) == 1
			select type (value => it%current)
			class is (equatable)
				call this%add(value)
			class default
				error stop macro_stringify(SET_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#elif SET_IS_ANY(T) == 1
			call this%add(it%current)
#elif SET_IS_STRING(T) == 1
			select type (value => it%current)
			type is (character(*))
				call this%add(value)
			class default
				error stop macro_stringify(SET_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#else
			select type (value => it%current)
			type is (SET_SELECT_TYPE(T))
				call this%add(value)
			class default
				error stop macro_stringify(SET_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#endif
		end do
	end function

	function SET_TYPE_NAME(T)_hash(key) result(hash)
		SET_DUMMY(T), intent(in) :: key
		!private
		integer(i8) :: hash
#if SET_IS_KNOWN(T) == 0
		hash = object_hash(key)
#else
		integer(i1), allocatable :: bytes(:)
#if SET_IS_OBJECT(T) == 1
		hash = key%get_hash()
#else
		call to_bytes(key, bytes)
		hash = fnv1a(bytes)
#endif
#endif
	end function

	logical function SET_TYPE_NAME(T)_key_equal(lhs, rhs) result(equal)
		SET_DUMMY(T), intent(in) :: lhs
		SET_DUMMY(T), intent(in) :: rhs
#if SET_USE_EQUALS(T) == 1
		equal = lhs .equals. rhs
#elif SET_USE_EQUALS(T) == 2
		equal = lhs .eqv. rhs
#else
		equal = lhs == rhs
#endif
	end function

	pure integer function SET_TYPE_NAME(T)_bucket(this, hash) result(bucket)
		class(SET_TYPE_NAME(T)), intent(in) :: this
		integer(i8), intent(in) :: hash
		!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function SET_TYPE_NAME(T)_find_slot(this, key, hash) result(slot)
		class(SET_TYPE_NAME(T)), intent(in) :: this
		SET_DUMMY(T), intent(in) :: key
		integer(i8), intent(in) :: hash
		!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = SET_TYPE_NAME(T)_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (SET_TYPE_NAME(T)_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function SET_TYPE_NAME(T)_contains(this, key)
		class(SET_TYPE_NAME(T)), intent(in) :: this
		SET_DUMMY(T), intent(in) :: key
		!private
		integer(i8) :: hash

		hash = SET_TYPE_NAME(T)_hash(key)

		SET_TYPE_NAME(T)_contains = SET_TYPE_NAME(T)_find_slot(this, key, hash) /= 0
	end function

	subroutine SET_TYPE_NAME(T)_add(this, key)
		class(SET_TYPE_NAME(T)), intent(inout) :: this
		SET_DUMMY(T), intent(in) :: key
		!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = SET_TYPE_NAME(T)_hash(key)

		slot = SET_TYPE_NAME(T)_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call SET_TYPE_NAME(T)_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call SET_TYPE_NAME(T)_grow(this)
		end if

		slot = SET_TYPE_NAME(T)_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

#if SET_IS_OBJECT(T) == 1 || SET_IS_ANY(T) == 1 || \
		SET_IS_EQUATABLE(T) == 1 || SET_IS_STRING(T) == 1
		allocate(this%items(slot)%key, source=key)
#else
		this%items(slot)%key = key
#endif
		bucket = SET_TYPE_NAME(T)_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function SET_TYPE_NAME(T)_free_slot(this) result(slot)
		class(SET_TYPE_NAME(T)), intent(inout) :: this
		!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call SET_TYPE_NAME(T)_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine SET_TYPE_NAME(T)_remove(this, key)
		class(SET_TYPE_NAME(T)), intent(inout) :: this
		SET_DUMMY(T), intent(in) :: key
		!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = SET_TYPE_NAME(T)_hash(key)
		if (this%bucket_count == 0) return
		bucket = SET_TYPE_NAME(T)_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (SET_TYPE_NAME(T)_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call SET_TYPE_NAME(T)_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine SET_TYPE_NAME(T)_release(this, slot)
		class(SET_TYPE_NAME(T)), intent(inout) :: this
		integer, intent(in) :: slot
#if SET_IS_OBJECT(T) == 1 || SET_IS_ANY(T) == 1 || \
		SET_IS_EQUATABLE(T) == 1 || SET_IS_STRING(T) == 1

		if (allocated(this%items(slot)%key)) then
			deallocate(this%items(slot)%key)
		end if
#endif
		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine SET_TYPE_NAME(T)_clear(this)
		class(SET_TYPE_NAME(T)), intent(inout) :: this
		!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call SET_TYPE_NAME(T)_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function SET_TYPE_NAME(T)_size(this)
		class(SET_TYPE_NAME(T)), intent(in) :: this

		SET_TYPE_NAME(T)_size = this%used
	end function

	pure logical function SET_TYPE_NAME(T)_is_empty(this)
		class(SET_TYPE_NAME(T)), intent(in) :: this

		SET_TYPE_NAME(T)_is_empty = this%used == 0
	end function

	pure integer function SET_TYPE_NAME(T)_capacity(this)
		class(SET_TYPE_NAME(T)), intent(in) :: this

		if (allocated(this%items)) then
			SET_TYPE_NAME(T)_capacity = size(this%items)
		else
			SET_TYPE_NAME(T)_capacity = 0
		end if
	end function

	subroutine SET_TYPE_NAME(T)_allocate(this, capacity)
		class(SET_TYPE_NAME(T)), intent(inout) :: this
		integer, intent(in) :: capacity
		!private
		integer :: i

		if (allocated(this%items)) then
			deallocate(this%items)
		end if

		if (allocated(this%buckets)) then
			deallocate(this%buckets)
		end if

		allocate(this%items(capacity))
		allocate(this%buckets(capacity))

		this%buckets = 0

		do i = 1, capacity
			this%items(i)%occupied = .false.
			this%items(i)%hash = 0_i8
			this%items(i)%next = 0
		end do
		this%capacity_ = capacity
		this%bucket_count = capacity
		this%used = 0
	end subroutine

	subroutine SET_TYPE_NAME(T)_grow(this)
		class(SET_TYPE_NAME(T)), intent(inout) :: this
		!private
		type(SET_TYPE_NAME(T)_item), allocatable :: old(:)
		integer, allocatable :: old_buckets(:)
		integer :: i, bucket,old_capacity, new_capacity

		call move_alloc(this%items, old)
		call move_alloc(this%buckets, old_buckets)

		old_capacity = size(old)

		new_capacity = max(8, 2 * old_capacity)

		allocate(this%items(new_capacity))
		allocate(this%buckets(new_capacity))

		this%buckets = 0
		this%capacity_ = new_capacity
		this%bucket_count = new_capacity

		do i = 1, old_capacity
			if (.not. old(i)%occupied) cycle

			this%items(i)%hash = old(i)%hash
			this%items(i)%occupied = .true.
			this%items(i)%next = 0

#if SET_IS_OBJECT(T) == 1 || SET_IS_ANY(T) == 1 || \
		SET_IS_EQUATABLE(T) == 1 || SET_IS_STRING(T) == 1
			call move_alloc(old(i)%key, this%items(i)%key)
#else
			this%items(i)%key = old(i)%key
#endif
			bucket = SET_TYPE_NAME(T)_bucket(this, this%items(i)%hash)
			this%items(i)%next = this%buckets(bucket)
			this%buckets(bucket) = i
		end do
		this%used = 0
		do i = 1, new_capacity
			if (this%items(i)%occupied) then
				this%used = this%used + 1
			end if
		end do
	end subroutine

	function SET_TYPE_NAME(T)_get_iterator(this) result(it)
		class(SET_TYPE_NAME(T)), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(SET_TYPE_NAME(T)_iterator :: it)
		select type(it)
		type is (SET_TYPE_NAME(T)_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function SET_TYPE_NAME(T)_iterator_move_next(this)
		class(SET_TYPE_NAME(T)_iterator), target, intent(inout) :: this
		!private
		SET_TYPE_NAME(T)_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				SET_TYPE_NAME(T)_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine SET_TYPE_NAME(T)_iterator_reset(this)
		class(SET_TYPE_NAME(T)_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine SET_TYPE_NAME(T)_iterator_assign(lhs, rhs)
		class(SET_TYPE_NAME(T)_iterator), intent(out) :: lhs
		type(SET_TYPE_NAME(T)_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine SET_TYPE_NAME(T)_iterator_finalize(this)
		type(SET_TYPE_NAME(T)_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine SET_TYPE_NAME(T)_finalize(this)
		type(SET_TYPE_NAME(T)), intent(inout) :: this
		!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call SET_TYPE_NAME(T)_release(this, i)
				end if
			end do
			deallocate(this%items)
		end if
		if (allocated(this%buckets)) then
			deallocate(this%buckets)
		end if
		this%used = 0
		this%capacity_ = 0
		this%bucket_count = 0
	end subroutine
end module
/*
 * ============================================================================
 * CLEANUP
 * ============================================================================
 */
#undef SET_TYPE
#undef SET_SELECT_TYPE
#undef SET_IS_KNOWN
#undef SET_DUMMY
#undef SET_COMPONENT

#undef SET_IS_STRING
#undef SET_IS_OBJECT
#undef SET_IS_EQUATABLE
#undef SET_IS_ANY
#undef SET_USE_EQUALS

#undef SET_TYPE_NAME
#undef SET_MODULE_NAME

#undef SET_USE_EQUALS_int8
#undef SET_USE_EQUALS_int16
#undef SET_USE_EQUALS_int32
#undef SET_USE_EQUALS_int64
#undef SET_USE_EQUALS_real32
#undef SET_USE_EQUALS_real64
#undef SET_USE_EQUALS_real128
#undef SET_USE_EQUALS_complex32
#undef SET_USE_EQUALS_complex64
#undef SET_USE_EQUALS_complex128
#undef SET_USE_EQUALS_logical
#undef SET_USE_EQUALS_string
#undef SET_USE_EQUALS_object
#undef SET_USE_EQUALS_equatable
#undef SET_USE_EQUALS_any

#undef SET_IS_KNOWN_int8
#undef SET_IS_KNOWN_int16
#undef SET_IS_KNOWN_int32
#undef SET_IS_KNOWN_int64
#undef SET_IS_KNOWN_real32
#undef SET_IS_KNOWN_real64
#undef SET_IS_KNOWN_real128
#undef SET_IS_KNOWN_complex32
#undef SET_IS_KNOWN_complex64
#undef SET_IS_KNOWN_complex128
#undef SET_IS_KNOWN_logical
#undef SET_IS_KNOWN_string
#undef SET_IS_KNOWN_object
#undef SET_IS_KNOWN_equatable
#undef SET_IS_KNOWN_any

#undef SET_TYPE_int8
#undef SET_TYPE_int16
#undef SET_TYPE_int32
#undef SET_TYPE_int64
#undef SET_TYPE_real32
#undef SET_TYPE_real64
#undef SET_TYPE_real128
#undef SET_TYPE_complex32
#undef SET_TYPE_complex64
#undef SET_TYPE_complex128
#undef SET_TYPE_logical
#undef SET_TYPE_string
#undef SET_TYPE_object
#undef SET_TYPE_equatable
#undef SET_TYPE_any

#undef SET_DUMMY_int8
#undef SET_DUMMY_int16
#undef SET_DUMMY_int32
#undef SET_DUMMY_int64
#undef SET_DUMMY_real32
#undef SET_DUMMY_real64
#undef SET_DUMMY_real128
#undef SET_DUMMY_complex32
#undef SET_DUMMY_complex64
#undef SET_DUMMY_complex128
#undef SET_DUMMY_logical
#undef SET_DUMMY_string
#undef SET_DUMMY_object
#undef SET_DUMMY_equatable
#undef SET_DUMMY_any

#undef SET_COMPONENT_int8
#undef SET_COMPONENT_int16
#undef SET_COMPONENT_int32
#undef SET_COMPONENT_int64
#undef SET_COMPONENT_real32
#undef SET_COMPONENT_real64
#undef SET_COMPONENT_real128
#undef SET_COMPONENT_complex32
#undef SET_COMPONENT_complex64
#undef SET_COMPONENT_complex128
#undef SET_COMPONENT_logical
#undef SET_COMPONENT_string
#undef SET_COMPONENT_object
#undef SET_COMPONENT_equatable
#undef SET_COMPONENT_any

#undef SET_IS_STRING_int8
#undef SET_IS_STRING_int16
#undef SET_IS_STRING_int32
#undef SET_IS_STRING_int64
#undef SET_IS_STRING_real32
#undef SET_IS_STRING_real64
#undef SET_IS_STRING_real128
#undef SET_IS_STRING_complex32
#undef SET_IS_STRING_complex64
#undef SET_IS_STRING_complex128
#undef SET_IS_STRING_logical
#undef SET_IS_STRING_string
#undef SET_IS_STRING_object
#undef SET_IS_STRING_equatable
#undef SET_IS_STRING_any

#undef SET_IS_OBJECT_int8
#undef SET_IS_OBJECT_int16
#undef SET_IS_OBJECT_int32
#undef SET_IS_OBJECT_int64
#undef SET_IS_OBJECT_real32
#undef SET_IS_OBJECT_real64
#undef SET_IS_OBJECT_real128
#undef SET_IS_OBJECT_complex32
#undef SET_IS_OBJECT_complex64
#undef SET_IS_OBJECT_complex128
#undef SET_IS_OBJECT_logical
#undef SET_IS_OBJECT_string
#undef SET_IS_OBJECT_object
#undef SET_IS_OBJECT_equatable
#undef SET_IS_OBJECT_any

#undef SET_IS_EQUATABLE_int8
#undef SET_IS_EQUATABLE_int16
#undef SET_IS_EQUATABLE_int32
#undef SET_IS_EQUATABLE_int64
#undef SET_IS_EQUATABLE_real32
#undef SET_IS_EQUATABLE_real64
#undef SET_IS_EQUATABLE_real128
#undef SET_IS_EQUATABLE_complex32
#undef SET_IS_EQUATABLE_complex64
#undef SET_IS_EQUATABLE_complex128
#undef SET_IS_EQUATABLE_logical
#undef SET_IS_EQUATABLE_string
#undef SET_IS_EQUATABLE_object
#undef SET_IS_EQUATABLE_equatable
#undef SET_IS_EQUATABLE_any

#undef SET_IS_ANY_int8
#undef SET_IS_ANY_int16
#undef SET_IS_ANY_int32
#undef SET_IS_ANY_int64
#undef SET_IS_ANY_real32
#undef SET_IS_ANY_real64
#undef SET_IS_ANY_real128
#undef SET_IS_ANY_complex32
#undef SET_IS_ANY_complex64
#undef SET_IS_ANY_complex128
#undef SET_IS_ANY_logical
#undef SET_IS_ANY_string
#undef SET_IS_ANY_object
#undef SET_IS_ANY_equatable
#undef SET_IS_ANY_any
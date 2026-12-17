/*
 * map.inc
 *
 * Generate one concrete hash map implementation.
 *
 * Usage:
 *
 * #define K int32
 * #define V real64
 * #include "map.inc"
 * #undef V
 * #undef K
 *
 * #define K string
 * #define V object
 * #include "map.inc"
 * #undef V
 * #undef K
 *
 * Custom derived types are supported for keys and/or values (stored by value;
 * custom keys must provide operator(==)):
 *
 * #define K my_key
 * #define V my_value
 * #define MAP_KEY_MODULE_TYPE my_key_m
 * #define MAP_VALUE_MODULE_TYPE my_value_m
 * #include "map.inc"
 * #undef MAP_VALUE_MODULE_TYPE
 * #undef MAP_KEY_MODULE_TYPE
 * #undef V
 * #undef K
 */

#ifndef K
#error "K must be defined before including map.inc"
#endif

#ifndef V
#error "V must be defined before including map.inc"
#endif

#include "macro.inc"

/*
 * ============================================================================
 * TYPE
 * ============================================================================
 */

#define MAP_TYPE_int8          integer(i1)
#define MAP_TYPE_int16         integer(i2)
#define MAP_TYPE_int32         integer(i4)
#define MAP_TYPE_int64         integer(i8)
#define MAP_TYPE_real32        real(r4)
#define MAP_TYPE_real64        real(r8)
#define MAP_TYPE_real128       real(r16)
#define MAP_TYPE_complex32     complex(r4)
#define MAP_TYPE_complex64     complex(r8)
#define MAP_TYPE_complex128    complex(r16)
#define MAP_TYPE_logical       logical
#define MAP_TYPE_string        character(:)
#define MAP_TYPE_object        class(object)
#define MAP_TYPE_equatable     class(equatable)
#define MAP_TYPE_any           class(*)

/*
 * ============================================================================
 * DUMMY TYPE
 * ============================================================================
 */

#define MAP_DUMMY_int8          integer(i1)
#define MAP_DUMMY_int16         integer(i2)
#define MAP_DUMMY_int32         integer(i4)
#define MAP_DUMMY_int64         integer(i8)
#define MAP_DUMMY_real32        real(r4)
#define MAP_DUMMY_real64        real(r8)
#define MAP_DUMMY_real128       real(r16)
#define MAP_DUMMY_complex32     complex(r4)
#define MAP_DUMMY_complex64     complex(r8)
#define MAP_DUMMY_complex128    complex(r16)
#define MAP_DUMMY_logical       logical
#define MAP_DUMMY_string        character(*)
#define MAP_DUMMY_object        class(object)
#define MAP_DUMMY_equatable     class(equatable)
#define MAP_DUMMY_any           class(*)

/*
 * ============================================================================
 * COMPONENT
 * ============================================================================
 */

#define MAP_COMPONENT_int8          integer(i1)
#define MAP_COMPONENT_int16         integer(i2)
#define MAP_COMPONENT_int32         integer(i4)
#define MAP_COMPONENT_int64         integer(i8)
#define MAP_COMPONENT_real32        real(r4)
#define MAP_COMPONENT_real64        real(r8)
#define MAP_COMPONENT_real128       real(r16)
#define MAP_COMPONENT_complex32     complex(r4)
#define MAP_COMPONENT_complex64     complex(r8)
#define MAP_COMPONENT_complex128    complex(r16)
#define MAP_COMPONENT_logical       logical
#define MAP_COMPONENT_string        character(:), allocatable
#define MAP_COMPONENT_object        class(object), allocatable
#define MAP_COMPONENT_equatable     class(equatable), allocatable
#define MAP_COMPONENT_any           class(*), allocatable

/*
 * ============================================================================
 * DISPATCH
 * ============================================================================
 */

#define MAP_IS_STRING_int8          0
#define MAP_IS_STRING_int16         0
#define MAP_IS_STRING_int32         0
#define MAP_IS_STRING_int64         0
#define MAP_IS_STRING_real32        0
#define MAP_IS_STRING_real64        0
#define MAP_IS_STRING_real128       0
#define MAP_IS_STRING_complex32     0
#define MAP_IS_STRING_complex64     0
#define MAP_IS_STRING_complex128    0
#define MAP_IS_STRING_logical       0
#define MAP_IS_STRING_string        1
#define MAP_IS_STRING_object        0
#define MAP_IS_STRING_equatable     0
#define MAP_IS_STRING_any           0

#define MAP_IS_OBJECT_int8          0
#define MAP_IS_OBJECT_int16         0
#define MAP_IS_OBJECT_int32         0
#define MAP_IS_OBJECT_int64         0
#define MAP_IS_OBJECT_real32        0
#define MAP_IS_OBJECT_real64        0
#define MAP_IS_OBJECT_real128       0
#define MAP_IS_OBJECT_complex32     0
#define MAP_IS_OBJECT_complex64     0
#define MAP_IS_OBJECT_complex128    0
#define MAP_IS_OBJECT_logical       0
#define MAP_IS_OBJECT_string        0
#define MAP_IS_OBJECT_object        1
#define MAP_IS_OBJECT_equatable     0
#define MAP_IS_OBJECT_any           0

#define MAP_IS_EQUATABLE_int8       0
#define MAP_IS_EQUATABLE_int16      0
#define MAP_IS_EQUATABLE_int32      0
#define MAP_IS_EQUATABLE_int64      0
#define MAP_IS_EQUATABLE_real32     0
#define MAP_IS_EQUATABLE_real64     0
#define MAP_IS_EQUATABLE_real128    0
#define MAP_IS_EQUATABLE_complex32  0
#define MAP_IS_EQUATABLE_complex64  0
#define MAP_IS_EQUATABLE_complex128 0
#define MAP_IS_EQUATABLE_logical    0
#define MAP_IS_EQUATABLE_string     0
#define MAP_IS_EQUATABLE_object     0
#define MAP_IS_EQUATABLE_equatable  1
#define MAP_IS_EQUATABLE_any        0

#define MAP_IS_ANY_int8             0
#define MAP_IS_ANY_int16            0
#define MAP_IS_ANY_int32            0
#define MAP_IS_ANY_int64            0
#define MAP_IS_ANY_real32           0
#define MAP_IS_ANY_real64           0
#define MAP_IS_ANY_real128          0
#define MAP_IS_ANY_complex32        0
#define MAP_IS_ANY_complex64        0
#define MAP_IS_ANY_complex128       0
#define MAP_IS_ANY_logical          0
#define MAP_IS_ANY_string           0
#define MAP_IS_ANY_object           0
#define MAP_IS_ANY_equatable        0
#define MAP_IS_ANY_any              1

/*
 * ============================================================================
 * HELPERS
 * ============================================================================
 */

#define MAP_TYPE(T)              MACRO_CAT2(MAP_TYPE_,T)
#define MAP_DUMMY(T)             MACRO_CAT2(MAP_DUMMY_,T)
#define MAP_COMPONENT(T)         MACRO_CAT2(MAP_COMPONENT_,T)

/* Known type tokens; anything else is treated as a derived type name */
#define MAP_IS_KNOWN_int8 1
#define MAP_IS_KNOWN_int16 1
#define MAP_IS_KNOWN_int32 1
#define MAP_IS_KNOWN_int64 1
#define MAP_IS_KNOWN_real32 1
#define MAP_IS_KNOWN_real64 1
#define MAP_IS_KNOWN_real128 1
#define MAP_IS_KNOWN_complex32 1
#define MAP_IS_KNOWN_complex64 1
#define MAP_IS_KNOWN_complex128 1
#define MAP_IS_KNOWN_logical 1
#define MAP_IS_KNOWN_string 1
#define MAP_IS_KNOWN_object 1
#define MAP_IS_KNOWN_equatable 1
#define MAP_IS_KNOWN_any 1
#define MAP_IS_KNOWN(T)          MACRO_CAT2(MAP_IS_KNOWN_,T)

/*
 * Custom derived keys/values are stored by value. Custom keys must provide
 * operator(==) (type-bound, or inherited from equatable). They are hashed with
 * get_hash() when the type extends object, and the raw storage bytes otherwise.
 */
#if MAP_IS_KNOWN(K) == 1
#define MAP_KEY_DUMMY            MAP_DUMMY(K)
#define MAP_KEY_SELECT_TYPE      MAP_DUMMY(K)
#define MAP_KEY_COMPONENT        MAP_COMPONENT(K)
#else
#define MAP_KEY_DUMMY            type(K)
#define MAP_KEY_SELECT_TYPE      K
#define MAP_KEY_COMPONENT        type(K)
#endif
#if MAP_IS_KNOWN(V) == 1
#define MAP_VALUE_TYPE           MAP_TYPE(V)
#define MAP_VALUE_DUMMY          MAP_DUMMY(V)
#define MAP_VALUE_SELECT_TYPE    MAP_DUMMY(V)
#define MAP_VALUE_COMPONENT      MAP_COMPONENT(V)
#else
#define MAP_VALUE_TYPE           type(V)
#define MAP_VALUE_DUMMY          type(V)
#define MAP_VALUE_SELECT_TYPE    V
#define MAP_VALUE_COMPONENT      type(V)
#endif

#define MAP_IS_STRING(T)         MACRO_CAT2(MAP_IS_STRING_,T)
#define MAP_IS_OBJECT(T)         MACRO_CAT2(MAP_IS_OBJECT_,T)
#define MAP_IS_EQUATABLE(T)      MACRO_CAT2(MAP_IS_EQUATABLE_,T)
#define MAP_IS_ANY(T)            MACRO_CAT2(MAP_IS_ANY_,T)

#define MAP_TYPE_NAME(K,V)       MACRO_CAT4(map_,K,_,V)
#define MAP_MODULE_NAME(K,V)     MACRO_CAT4(collections_map_,K,_,V)

/*
 * ============================================================================
 * KEY EQUALITY
 * ============================================================================
 *
 * `any` uses the generic .equals. operator.
 *
 * object and equatable both provide == through equatable.
 */

#define MAP_USE_EQUALS_int8          0
#define MAP_USE_EQUALS_int16         0
#define MAP_USE_EQUALS_int32         0
#define MAP_USE_EQUALS_int64         0
#define MAP_USE_EQUALS_real32        0
#define MAP_USE_EQUALS_real64        0
#define MAP_USE_EQUALS_real128       0
#define MAP_USE_EQUALS_complex32     0
#define MAP_USE_EQUALS_complex64     0
#define MAP_USE_EQUALS_complex128    0
#define MAP_USE_EQUALS_logical       2
#define MAP_USE_EQUALS_string        0
#define MAP_USE_EQUALS_object        0
#define MAP_USE_EQUALS_equatable     0
#define MAP_USE_EQUALS_any           1

#define MAP_USE_EQUALS(T) MACRO_CAT2(MAP_USE_EQUALS_,T)

module MAP_MODULE_NAME(K,V)
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable
	use collections_common, only: function_selector
#if MAP_IS_KNOWN(K) == 0
	use collections_object, only : object_hash => hash
#endif
#ifdef MAP_KEY_MODULE_TYPE
	use MAP_KEY_MODULE_TYPE, only: K
#endif
#ifdef MAP_VALUE_MODULE_TYPE
	use MAP_VALUE_MODULE_TYPE, only: V
#endif

	implicit none; private

	public :: iterator, &
			add, &
			remove, &
			contains, &
			find, &
			get, &
			clear, &
			size, &
			is_empty, &
			capacity, &
			get_iterator

	type, public :: MAP_TYPE_NAME(K,V)_pair
		MAP_KEY_COMPONENT :: key
		MAP_VALUE_COMPONENT :: value
	end type

	type, private :: MAP_TYPE_NAME(K,V)_item
		type(MAP_TYPE_NAME(K,V)_pair) :: pair
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: MAP_TYPE_NAME(K,V)_iterator
	private
		class(MAP_TYPE_NAME(K,V)), pointer :: map => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => MAP_TYPE_NAME(K,V)_iterator_move_next
		procedure, pass(this), public :: reset => MAP_TYPE_NAME(K,V)_iterator_reset
		procedure, pass(lhs), private :: assign => MAP_TYPE_NAME(K,V)_iterator_assign
		generic :: assignment(=) => assign
		final :: MAP_TYPE_NAME(K,V)_iterator_finalize
	end type

	type, extends(iterable), public :: MAP_TYPE_NAME(K,V)
	private
		type(MAP_TYPE_NAME(K,V)_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => MAP_TYPE_NAME(K,V)_add
		procedure, pass(this), public :: remove => MAP_TYPE_NAME(K,V)_remove
		procedure, pass(this), public :: contains => MAP_TYPE_NAME(K,V)_contains
		procedure, pass(this), public :: find => MAP_TYPE_NAME(K,V)_find
		procedure, pass(this), public :: get => MAP_TYPE_NAME(K,V)_get
		procedure, pass(this), public :: clear => MAP_TYPE_NAME(K,V)_clear
		procedure, pass(this), public :: size => MAP_TYPE_NAME(K,V)_size
		procedure, pass(this), public :: is_empty => MAP_TYPE_NAME(K,V)_is_empty
		procedure, pass(this), public :: capacity => MAP_TYPE_NAME(K,V)_capacity
		procedure, pass(this), public :: get_iterator => MAP_TYPE_NAME(K,V)_get_iterator
		final :: MAP_TYPE_NAME(K,V)_finalize
	end type
	
	interface add
		module procedure :: MAP_TYPE_NAME(K,V)_add
	end interface
	
	interface remove
		module procedure :: MAP_TYPE_NAME(K,V)_remove
	end interface
	
	interface contains
		module procedure :: MAP_TYPE_NAME(K,V)_contains
	end interface
	
	interface find
		module procedure :: MAP_TYPE_NAME(K,V)_find
	end interface
	
	interface get
		module procedure :: MAP_TYPE_NAME(K,V)_get
	end interface
	
	interface clear
		module procedure :: MAP_TYPE_NAME(K,V)_clear
	end interface
	
	interface size
		module procedure :: MAP_TYPE_NAME(K,V)_size
	end interface
	
	interface is_empty
		module procedure :: MAP_TYPE_NAME(K,V)_is_empty
	end interface
	
	interface capacity
		module procedure :: MAP_TYPE_NAME(K,V)_capacity
	end interface
	
	interface get_iterator
		module procedure :: MAP_TYPE_NAME(K,V)_get_iterator
	end interface

	interface MAP_TYPE_NAME(K,V)
		module procedure :: MAP_TYPE_NAME(K,V)_from_array
		module procedure :: MAP_TYPE_NAME(K,V)_from_iterable
		module procedure :: MAP_TYPE_NAME(K,V)_from_array_selector
		module procedure :: MAP_TYPE_NAME(K,V)_from_iterable_selector
	end interface

contains
	
	function MAP_TYPE_NAME(K,V)_from_array(values) result(this)
    	type(MAP_TYPE_NAME(K,V)) :: this
		type(MAP_TYPE_NAME(K,V)_pair), intent(in) :: values(:)

		integer :: i

		do i = 1, size(values)
			call this%add(values(i)%key, values(i)%value)
		end do
	end function

	function MAP_TYPE_NAME(K,V)_from_iterable(source) result(this)
		type(MAP_TYPE_NAME(K,V)) :: this
		class(iterable), intent(in) :: source

		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())
			select type (pair => it%current)
			type is (MAP_TYPE_NAME(K,V)_pair)
				call this%add(pair%key, pair%value)
			class default
				error stop "map: iterable element is not a key-value pair"
			end select
		end do
	end function

	function MAP_TYPE_NAME(K,V)_from_array_selector(values, f) result(this)
		type(MAP_TYPE_NAME(K,V)) :: this
		MAP_VALUE_DUMMY, intent(in) :: values(:)
		procedure(function_selector) :: f
		!private
		integer :: i

		do i = 1, size(values)
			select type (key => f(values(i)))
#if MAP_IS_OBJECT(K) == 1
			class is (object)
#elif MAP_IS_EQUATABLE(K) == 1
			class is (equatable)
#elif MAP_IS_ANY(K) == 1

#else
			type is (MAP_KEY_SELECT_TYPE)
#endif
#if MAP_IS_ANY(K) == 0
				call this%add(key, values(i))
#endif
			class default
#if MAP_IS_ANY(K) == 1
				call this%add(key, values(i))
#else
				error stop "map: key element is not compatible"
#endif
			end select
		end do
	end function

	function MAP_TYPE_NAME(K,V)_from_iterable_selector(source, f) result(this)
		type(MAP_TYPE_NAME(K,V)) :: this
		class(iterable), intent(in) :: source
		procedure(function_selector) :: f
		!private
		class(iterator), allocatable :: it
		
		it = source%get_iterator()

		do while (it%move_next())
			select type (key => f(it%current))
#if MAP_IS_OBJECT(K) == 1
			class is (object)
#elif MAP_IS_EQUATABLE(K) == 1
			class is (equatable)
#elif MAP_IS_ANY(K) == 1

#else
			type is (MAP_KEY_SELECT_TYPE)
#endif

#if MAP_IS_ANY(K) == 0
				select type (value => it%current)
#if MAP_IS_OBJECT(V) == 1
				class is (object)
#elif MAP_IS_EQUATABLE(V) == 1
				class is (equatable)
#elif MAP_IS_ANY(V) == 1
				class default
#else
				type is (MAP_VALUE_SELECT_TYPE)
#endif
					call this%add(key, value)
				end select
#endif
			class default
#if MAP_IS_ANY(K) == 1
				select type (value => it%current)
#if MAP_IS_OBJECT(V) == 1
				class is (object)
#elif MAP_IS_EQUATABLE(V) == 1
				class is (equatable)
#elif MAP_IS_ANY(V) == 1
				class default
#else
				type is (MAP_VALUE_SELECT_TYPE)
#endif
					call this%add(key, value)
				end select
#else
					error stop "map: key element is not compatible"
#endif
			end select
		end do
	end function

	function MAP_TYPE_NAME(K,V)_hash(key) result(hash)
		MAP_KEY_DUMMY, intent(in) :: key
		integer(i8) :: hash
		!private
#if MAP_IS_KNOWN(K) == 0
		hash = object_hash(key)
#else
		integer(i1), allocatable :: bytes(:)
#if MAP_IS_OBJECT(K) == 1
		hash = key%get_hash()
#else
		call to_bytes(key, bytes)
		hash = fnv1a(bytes)
#endif
#endif
	end function

	logical function MAP_TYPE_NAME(K,V)_key_equal(lhs, rhs) result(equal)
		MAP_KEY_DUMMY, intent(in) :: lhs
		MAP_KEY_DUMMY, intent(in) :: rhs
#if MAP_USE_EQUALS(K) == 1
    equal = lhs .equals. rhs
#elif MAP_USE_EQUALS(K) == 2
	equal = lhs .eqv. rhs
#else
    equal = lhs == rhs
#endif
	end function

	pure integer function MAP_TYPE_NAME(K,V)_bucket(this, hash) result(bucket)
		class(MAP_TYPE_NAME(K,V)), intent(in) :: this
		integer(i8), intent(in) :: hash
		!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function MAP_TYPE_NAME(K,V)_find_slot(this, key, hash) result(slot)
		class(MAP_TYPE_NAME(K,V)), intent(in) :: this
		MAP_KEY_DUMMY, intent(in) :: key
		integer(i8), intent(in) :: hash
		!private
		integer :: bucket
		integer :: index

		slot = 0

		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return

		bucket = MAP_TYPE_NAME(K,V)_bucket(this, hash)
		index = this%buckets(bucket)

		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (MAP_TYPE_NAME(K,V)_key_equal( &
						this%items(index)%pair%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function MAP_TYPE_NAME(K,V)_contains(this, key)
		class(MAP_TYPE_NAME(K,V)), intent(in) :: this
		MAP_KEY_DUMMY, intent(in) :: key
		!private
		integer(i8) :: hash

		hash = MAP_TYPE_NAME(K,V)_hash(key)

		MAP_TYPE_NAME(K,V)_contains = &
			MAP_TYPE_NAME(K,V)_find_slot(this, key, hash) /= 0
	end function

	subroutine MAP_TYPE_NAME(K,V)_add(this, key, value)
		class(MAP_TYPE_NAME(K,V)), intent(inout) :: this
		MAP_KEY_DUMMY, intent(in) :: key
		MAP_VALUE_DUMMY, intent(in) :: value
		!private
		integer(i8) :: bucket, hash, slot

		hash = MAP_TYPE_NAME(K,V)_hash(key)
		slot = MAP_TYPE_NAME(K,V)_find_slot(this, key, hash)

		if (slot /= 0) then
#if MAP_IS_OBJECT(V) == 1 || MAP_IS_ANY(V) == 1 || MAP_IS_EQUATABLE(V) == 1
			if (allocated(this%items(slot)%pair%value)) deallocate(this%items(slot)%pair%value)
			allocate(this%items(slot)%pair%value, source=value)
#else
			this%items(slot)%pair%value = value
#endif
			return
		end if

		if (.not. allocated(this%items)) then
			call MAP_TYPE_NAME(K,V)_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call MAP_TYPE_NAME(K,V)_grow(this)
		end if

		slot = MAP_TYPE_NAME(K,V)_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash
#if MAP_IS_OBJECT(K) == 1 || MAP_IS_ANY(K) == 1 || MAP_IS_EQUATABLE(K) == 1 || MAP_IS_STRING(K) == 1
		allocate(this%items(slot)%pair%key, source=key)
#else
		this%items(slot)%pair%key = key
#endif

#if MAP_IS_OBJECT(V) == 1 || MAP_IS_ANY(V) == 1 || MAP_IS_EQUATABLE(V) == 1 || MAP_IS_STRING(V) == 1
		allocate(this%items(slot)%pair%value, source=value)
#else
		this%items(slot)%pair%value = value
#endif
		bucket = MAP_TYPE_NAME(K,V)_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function MAP_TYPE_NAME(K,V)_free_slot(this) result(slot)
		class(MAP_TYPE_NAME(K,V)), intent(inout) :: this
		!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do

		call MAP_TYPE_NAME(K,V)_grow(this)

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "map: no free slot"
	end function

	function MAP_TYPE_NAME(K,V)_find(this, key) result(value)
		class(MAP_TYPE_NAME(K,V)), target, intent(in) :: this
		MAP_KEY_DUMMY, intent(in) :: key
		MAP_VALUE_TYPE, pointer :: value
		!private
		integer(i8) :: hash, slot

		nullify(value)
		hash = MAP_TYPE_NAME(K,V)_hash(key)
		slot = MAP_TYPE_NAME(K,V)_find_slot(this, key, hash)
		if (slot == 0) return
#if MAP_IS_OBJECT(V) == 1 || MAP_IS_ANY(V) == 1 || MAP_IS_EQUATABLE(V) == 1 || MAP_IS_STRING(V) == 1
		value => this%items(slot)%pair%value
#else
		value => this%items(slot)%pair%value
#endif
	end function

	function MAP_TYPE_NAME(K,V)_get(this, key) result(value)
		class(MAP_TYPE_NAME(K,V)), intent(in) :: this
		MAP_KEY_DUMMY, intent(in) :: key
		MAP_VALUE_TYPE, allocatable :: value
		!private
		integer(i8) :: hash, slot

		hash = MAP_TYPE_NAME(K,V)_hash(key)
		slot = MAP_TYPE_NAME(K,V)_find_slot(this, key, hash)
		if (slot == 0) return
#if MAP_IS_OBJECT(V) == 1 || MAP_IS_ANY(V) == 1 || MAP_IS_EQUATABLE(V) == 1 || MAP_IS_STRING(V) == 1
		! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(slot)%pair%value)
			allocate(value, source=item)
		end associate
#else
		value = this%items(slot)%pair%value
#endif
	end function

	subroutine MAP_TYPE_NAME(K,V)_remove(this, key)
		class(MAP_TYPE_NAME(K,V)), intent(inout) :: this
		MAP_KEY_DUMMY, intent(in) :: key

		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = MAP_TYPE_NAME(K,V)_hash(key)
		if (this%bucket_count == 0) return
		bucket = MAP_TYPE_NAME(K,V)_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (MAP_TYPE_NAME(K,V)_key_equal( &
						this%items(index)%pair%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call MAP_TYPE_NAME(K,V)_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine MAP_TYPE_NAME(K,V)_release(this, slot)
		class(MAP_TYPE_NAME(K,V)), intent(inout) :: this
		integer, intent(in) :: slot
#if MAP_IS_OBJECT(K) == 1 || MAP_IS_ANY(K) == 1 || MAP_IS_EQUATABLE(K) == 1 || MAP_IS_STRING(K) == 1
		if (allocated(this%items(slot)%pair%key)) then
			deallocate(this%items(slot)%pair%key)
		end if
#endif
#if MAP_IS_OBJECT(V) == 1 || MAP_IS_ANY(V) == 1 || MAP_IS_EQUATABLE(V) == 1 || MAP_IS_STRING(V) == 1
		if (allocated(this%items(slot)%pair%value)) then
			deallocate(this%items(slot)%pair%value)
		end if
#endif
		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine MAP_TYPE_NAME(K,V)_clear(this)
		class(MAP_TYPE_NAME(K,V)), intent(inout) :: this
		!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call MAP_TYPE_NAME(K,V)_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function MAP_TYPE_NAME(K,V)_size(this)
		class(MAP_TYPE_NAME(K,V)), intent(in) :: this

		MAP_TYPE_NAME(K,V)_size = this%used
	end function

	pure logical function MAP_TYPE_NAME(K,V)_is_empty(this)
		class(MAP_TYPE_NAME(K,V)), intent(in) :: this

		MAP_TYPE_NAME(K,V)_is_empty = this%used == 0
	end function

	pure integer function MAP_TYPE_NAME(K,V)_capacity(this)
		class(MAP_TYPE_NAME(K,V)), intent(in) :: this

		if (allocated(this%items)) then
			MAP_TYPE_NAME(K,V)_capacity = size(this%items)
		else
			MAP_TYPE_NAME(K,V)_capacity = 0
		end if
	end function

	subroutine MAP_TYPE_NAME(K,V)_allocate(this, capacity)
		class(MAP_TYPE_NAME(K,V)), intent(inout) :: this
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

	subroutine MAP_TYPE_NAME(K,V)_grow(this)
		class(MAP_TYPE_NAME(K,V)), intent(inout) :: this

		type(MAP_TYPE_NAME(K,V)_item), allocatable :: old(:)
		integer, allocatable :: old_buckets(:)

		integer :: old_capacity
		integer :: new_capacity

		integer :: i
		integer :: bucket
		integer :: next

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

			call MAP_TYPE_NAME(K,V)_move_pair(this%items(i)%pair, old(i)%pair)

			bucket = MAP_TYPE_NAME(K,V)_bucket(this, this%items(i)%hash)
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

	subroutine MAP_TYPE_NAME(K,V)_move_pair(lhs, rhs)
		type(MAP_TYPE_NAME(K,V)_pair), intent(inout) :: lhs
		type(MAP_TYPE_NAME(K,V)_pair), intent(inout) :: rhs
#if MAP_IS_OBJECT(K) == 1 || MAP_IS_ANY(K) == 1 || MAP_IS_EQUATABLE(K) == 1 || MAP_IS_STRING(K) == 1
		call move_alloc(rhs%key, lhs%key)
#else
		lhs%key = rhs%key
#endif

#if MAP_IS_OBJECT(V) == 1 || MAP_IS_ANY(V) == 1 || MAP_IS_EQUATABLE(V) == 1 || MAP_IS_STRING(V) == 1
		call move_alloc(rhs%value, lhs%value)
#else
		lhs%value = rhs%value
#endif
	end subroutine

	function MAP_TYPE_NAME(K,V)_get_iterator(this) result(it)
		class(MAP_TYPE_NAME(K,V)), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(MAP_TYPE_NAME(K,V)_iterator :: it)
		select type(it)
		type is (MAP_TYPE_NAME(K,V)_iterator)
			it%map => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function MAP_TYPE_NAME(K,V)_iterator_move_next(this)
		class(MAP_TYPE_NAME(K,V)_iterator), target, intent(inout) :: this
		!private
		MAP_TYPE_NAME(K,V)_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%map)) return
		do while (this%index <= size(this%map%items))
			if (this%map%items(this%index)%occupied) then
				this%current => this%map%items(this%index)%pair
				this%index = this%index + 1
				MAP_TYPE_NAME(K,V)_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine MAP_TYPE_NAME(K,V)_iterator_reset(this)
		class(MAP_TYPE_NAME(K,V)_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine MAP_TYPE_NAME(K,V)_iterator_assign(lhs, rhs)
		class(MAP_TYPE_NAME(K,V)_iterator), intent(out) :: lhs
		type(MAP_TYPE_NAME(K,V)_iterator), intent(in) :: rhs

		lhs%map => rhs%map
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine MAP_TYPE_NAME(K,V)_iterator_finalize(this)
		type(MAP_TYPE_NAME(K,V)_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%map)
	end subroutine

	subroutine MAP_TYPE_NAME(K,V)_finalize(this)
		type(MAP_TYPE_NAME(K,V)), intent(inout) :: this
		!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call MAP_TYPE_NAME(K,V)_release(this, i)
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
#undef MAP_TYPE
#undef MAP_DUMMY
#undef MAP_COMPONENT
#undef MAP_IS_KNOWN
#undef MAP_KEY_DUMMY
#undef MAP_KEY_SELECT_TYPE
#undef MAP_KEY_COMPONENT
#undef MAP_VALUE_TYPE
#undef MAP_VALUE_DUMMY
#undef MAP_VALUE_SELECT_TYPE
#undef MAP_VALUE_COMPONENT

#undef MAP_IS_STRING
#undef MAP_IS_OBJECT
#undef MAP_IS_EQUATABLE
#undef MAP_IS_ANY

#undef MAP_TYPE_NAME
#undef MAP_MODULE_NAME

#undef MAP_USE_EQUALS

#undef MAP_USE_EQUALS_int8
#undef MAP_USE_EQUALS_int16
#undef MAP_USE_EQUALS_int32
#undef MAP_USE_EQUALS_int64
#undef MAP_USE_EQUALS_real32
#undef MAP_USE_EQUALS_real64
#undef MAP_USE_EQUALS_real128
#undef MAP_USE_EQUALS_complex32
#undef MAP_USE_EQUALS_complex64
#undef MAP_USE_EQUALS_complex128
#undef MAP_USE_EQUALS_logical
#undef MAP_USE_EQUALS_string
#undef MAP_USE_EQUALS_object
#undef MAP_USE_EQUALS_equatable
#undef MAP_USE_EQUALS_any

#undef MAP_IS_KNOWN_int8
#undef MAP_IS_KNOWN_int16
#undef MAP_IS_KNOWN_int32
#undef MAP_IS_KNOWN_int64
#undef MAP_IS_KNOWN_real32
#undef MAP_IS_KNOWN_real64
#undef MAP_IS_KNOWN_real128
#undef MAP_IS_KNOWN_complex32
#undef MAP_IS_KNOWN_complex64
#undef MAP_IS_KNOWN_complex128
#undef MAP_IS_KNOWN_logical
#undef MAP_IS_KNOWN_string
#undef MAP_IS_KNOWN_object
#undef MAP_IS_KNOWN_equatable
#undef MAP_IS_KNOWN_any

#undef MAP_TYPE_int8
#undef MAP_TYPE_int16
#undef MAP_TYPE_int32
#undef MAP_TYPE_int64
#undef MAP_TYPE_real32
#undef MAP_TYPE_real64
#undef MAP_TYPE_real128
#undef MAP_TYPE_complex32
#undef MAP_TYPE_complex64
#undef MAP_TYPE_complex128
#undef MAP_TYPE_logical
#undef MAP_TYPE_string
#undef MAP_TYPE_object
#undef MAP_TYPE_equatable
#undef MAP_TYPE_any

#undef MAP_DUMMY_int8
#undef MAP_DUMMY_int16
#undef MAP_DUMMY_int32
#undef MAP_DUMMY_int64
#undef MAP_DUMMY_real32
#undef MAP_DUMMY_real64
#undef MAP_DUMMY_real128
#undef MAP_DUMMY_complex32
#undef MAP_DUMMY_complex64
#undef MAP_DUMMY_complex128
#undef MAP_DUMMY_logical
#undef MAP_DUMMY_string
#undef MAP_DUMMY_object
#undef MAP_DUMMY_equatable
#undef MAP_DUMMY_any

#undef MAP_COMPONENT_int8
#undef MAP_COMPONENT_int16
#undef MAP_COMPONENT_int32
#undef MAP_COMPONENT_int64
#undef MAP_COMPONENT_real32
#undef MAP_COMPONENT_real64
#undef MAP_COMPONENT_real128
#undef MAP_COMPONENT_complex32
#undef MAP_COMPONENT_complex64
#undef MAP_COMPONENT_complex128
#undef MAP_COMPONENT_logical
#undef MAP_COMPONENT_string
#undef MAP_COMPONENT_object
#undef MAP_COMPONENT_equatable
#undef MAP_COMPONENT_any

#undef MAP_IS_STRING_int8
#undef MAP_IS_STRING_int16
#undef MAP_IS_STRING_int32
#undef MAP_IS_STRING_int64
#undef MAP_IS_STRING_real32
#undef MAP_IS_STRING_real64
#undef MAP_IS_STRING_real128
#undef MAP_IS_STRING_complex32
#undef MAP_IS_STRING_complex64
#undef MAP_IS_STRING_complex128
#undef MAP_IS_STRING_logical
#undef MAP_IS_STRING_string
#undef MAP_IS_STRING_object
#undef MAP_IS_STRING_equatable
#undef MAP_IS_STRING_any

#undef MAP_IS_OBJECT_int8
#undef MAP_IS_OBJECT_int16
#undef MAP_IS_OBJECT_int32
#undef MAP_IS_OBJECT_int64
#undef MAP_IS_OBJECT_real32
#undef MAP_IS_OBJECT_real64
#undef MAP_IS_OBJECT_real128
#undef MAP_IS_OBJECT_complex32
#undef MAP_IS_OBJECT_complex64
#undef MAP_IS_OBJECT_complex128
#undef MAP_IS_OBJECT_logical
#undef MAP_IS_OBJECT_string
#undef MAP_IS_OBJECT_object
#undef MAP_IS_OBJECT_equatable
#undef MAP_IS_OBJECT_any

#undef MAP_IS_EQUATABLE_int8
#undef MAP_IS_EQUATABLE_int16
#undef MAP_IS_EQUATABLE_int32
#undef MAP_IS_EQUATABLE_int64
#undef MAP_IS_EQUATABLE_real32
#undef MAP_IS_EQUATABLE_real64
#undef MAP_IS_EQUATABLE_real128
#undef MAP_IS_EQUATABLE_complex32
#undef MAP_IS_EQUATABLE_complex64
#undef MAP_IS_EQUATABLE_complex128
#undef MAP_IS_EQUATABLE_logical
#undef MAP_IS_EQUATABLE_string
#undef MAP_IS_EQUATABLE_object
#undef MAP_IS_EQUATABLE_equatable
#undef MAP_IS_EQUATABLE_any

#undef MAP_IS_ANY_int8
#undef MAP_IS_ANY_int16
#undef MAP_IS_ANY_int32
#undef MAP_IS_ANY_int64
#undef MAP_IS_ANY_real32
#undef MAP_IS_ANY_real64
#undef MAP_IS_ANY_real128
#undef MAP_IS_ANY_complex32
#undef MAP_IS_ANY_complex64
#undef MAP_IS_ANY_complex128
#undef MAP_IS_ANY_logical
#undef MAP_IS_ANY_string
#undef MAP_IS_ANY_object
#undef MAP_IS_ANY_equatable
#undef MAP_IS_ANY_any
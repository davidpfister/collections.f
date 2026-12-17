/*
 * list.inc
 *
 * Generate one concrete list implementation.
 *
 * Usage:
 *
 * #define T int4
 * #include "list.inc"
 * #undef T
 *
 * #define T real8
 * #include "list.inc"
 * #undef T
 *
 * #define T string
 * #include "list.inc"
 * #undef T/*
 * list.inc
 *
 * Generate one concrete list implementation.
 *
 * Usage:
 *
 * #define T int4
 * #include "list.inc"
 * #undef T
 *
 * #define T real8
 * #include "list.inc"
 * #undef T
 *
 * #define T string
 * #include "list.inc"
 * #undef T
 *
 * #define T object
 * #include "list.inc"
 * #undef T
 *
 * #define T equatable
 * #include "list.inc"
 * #undef T
 *
 * #define T any
 * #include "list.inc"
 * #undef T
 *
 * Or for a custom derived type (stored by value):
 *
 * #define T my_type
 * #define LIST_MODULE_TYPE my_type_m
 * #include "list.inc"
 * #undef LIST_MODULE_TYPE
 * #undef T
 *
 * Generated types:
 *
 * list_int8
 * list_int16
 * list_int32
 * list_int64
 * list_real32
 * list_real64
 * list_real128
 * list_complex32
 * list_complex64
 * list_complex128
 * list_logical
 * list_string
 * list_object
 * list_equatable
 * list_any
 */
#ifndef T
#error "T must be defined before including list.inc"
#endif

#include "macro.inc"
/*
 * ============================================================================
 * TYPE
 * ============================================================================
 */
#define LIST_TYPE_int8            integer(i1)
#define LIST_TYPE_int16           integer(i2)
#define LIST_TYPE_int32           integer(i4)
#define LIST_TYPE_int64           integer(i8)
#define LIST_TYPE_real32          real(r4)
#define LIST_TYPE_real64          real(r8)
#define LIST_TYPE_real128         real(r16)
#define LIST_TYPE_complex32       complex(r4)
#define LIST_TYPE_complex64       complex(r8)
#define LIST_TYPE_complex128      complex(r16)
#define LIST_TYPE_logical         logical
#define LIST_TYPE_string          character(:)
#define LIST_TYPE_object          class(object)
#define LIST_TYPE_equatable       class(equatable)
#define LIST_TYPE_any             class(*)
/*
 * ============================================================================
 * KIND
 * ============================================================================
 */
#define LIST_KIND_int8            i1
#define LIST_KIND_int16           i2
#define LIST_KIND_int32           i4
#define LIST_KIND_int64           i8
#define LIST_KIND_real32          r4
#define LIST_KIND_real64          r8
#define LIST_KIND_real128         r16
#define LIST_KIND_complex32       r4
#define LIST_KIND_complex64       r8
#define LIST_KIND_complex128      r16
#define LIST_KIND_logical
#define LIST_KIND_string
#define LIST_KIND_object
#define LIST_KIND_equatable
#define LIST_KIND_any
/*
 * ============================================================================
 * DISPATCH
 * ============================================================================
 */
#define LIST_IS_OBJECT_int8       0
#define LIST_IS_OBJECT_int16      0
#define LIST_IS_OBJECT_int32      0
#define LIST_IS_OBJECT_int64      0
#define LIST_IS_OBJECT_real32     0
#define LIST_IS_OBJECT_real64     0
#define LIST_IS_OBJECT_real128    0
#define LIST_IS_OBJECT_complex32  0
#define LIST_IS_OBJECT_complex64  0
#define LIST_IS_OBJECT_complex128 0
#define LIST_IS_OBJECT_logical    0
#define LIST_IS_OBJECT_string     0
#define LIST_IS_OBJECT_object     1
#define LIST_IS_OBJECT_equatable  0
#define LIST_IS_OBJECT_any        0
#define LIST_IS_EQUATABLE_int8       0
#define LIST_IS_EQUATABLE_int16      0
#define LIST_IS_EQUATABLE_int32      0
#define LIST_IS_EQUATABLE_int64      0
#define LIST_IS_EQUATABLE_real32     0
#define LIST_IS_EQUATABLE_real64     0
#define LIST_IS_EQUATABLE_real128    0
#define LIST_IS_EQUATABLE_complex32  0
#define LIST_IS_EQUATABLE_complex64  0
#define LIST_IS_EQUATABLE_complex128 0
#define LIST_IS_EQUATABLE_logical    0
#define LIST_IS_EQUATABLE_string     0
#define LIST_IS_EQUATABLE_object     0
#define LIST_IS_EQUATABLE_equatable  1
#define LIST_IS_EQUATABLE_any        0
#define LIST_IS_ANY_int8          0
#define LIST_IS_ANY_int16         0
#define LIST_IS_ANY_int32         0
#define LIST_IS_ANY_int64         0
#define LIST_IS_ANY_real32        0
#define LIST_IS_ANY_real64        0
#define LIST_IS_ANY_real128       0
#define LIST_IS_ANY_complex32     0
#define LIST_IS_ANY_complex64     0
#define LIST_IS_ANY_complex128    0
#define LIST_IS_ANY_logical       0
#define LIST_IS_ANY_string        0
#define LIST_IS_ANY_object        0
#define LIST_IS_ANY_equatable     0
#define LIST_IS_ANY_any           1
#define LIST_IS_STRING_int8       0
#define LIST_IS_STRING_int16      0
#define LIST_IS_STRING_int32      0
#define LIST_IS_STRING_int64      0
#define LIST_IS_STRING_real32     0
#define LIST_IS_STRING_real64     0
#define LIST_IS_STRING_real128    0
#define LIST_IS_STRING_complex32  0
#define LIST_IS_STRING_complex64  0
#define LIST_IS_STRING_complex128 0
#define LIST_IS_STRING_logical    0
#define LIST_IS_STRING_string     1
#define LIST_IS_STRING_object     0
#define LIST_IS_STRING_equatable  0
#define LIST_IS_STRING_any        0
/*
 * ============================================================================
 * Equality
 * ============================================================================
 */
#define LIST_EQUAL_int8(a,b)            ((a) == (b))
#define LIST_EQUAL_int16(a,b)           ((a) == (b))
#define LIST_EQUAL_int32(a,b)           ((a) == (b))
#define LIST_EQUAL_int64(a,b)           ((a) == (b))
#define LIST_EQUAL_real32(a,b)          ((a) == (b))
#define LIST_EQUAL_real64(a,b)          ((a) == (b))
#define LIST_EQUAL_real128(a,b)         ((a) == (b))
#define LIST_EQUAL_complex32(a,b)       ((a) == (b))
#define LIST_EQUAL_complex64(a,b)       ((a) == (b))
#define LIST_EQUAL_complex128(a,b)      ((a) == (b))
#define LIST_EQUAL_logical(a,b)         ((a) .eqv. (b))
#define LIST_EQUAL_string(a,b)          ((a) == (b))
#define LIST_EQUAL_object(a,b)          ((a) .equals. (b))
#define LIST_EQUAL_equatable(a,b)       ((a) .equals. (b))
#define LIST_EQUAL_any(a,b)             ((a) .equals. (b))
/*
 * ============================================================================
 * HELPERS
 * ============================================================================
 */
/* Known type tokens; anything else is treated as a derived type name */
#define LIST_IS_KNOWN_int8 1
#define LIST_IS_KNOWN_int16 1
#define LIST_IS_KNOWN_int32 1
#define LIST_IS_KNOWN_int64 1
#define LIST_IS_KNOWN_real32 1
#define LIST_IS_KNOWN_real64 1
#define LIST_IS_KNOWN_real128 1
#define LIST_IS_KNOWN_complex32 1
#define LIST_IS_KNOWN_complex64 1
#define LIST_IS_KNOWN_complex128 1
#define LIST_IS_KNOWN_logical 1
#define LIST_IS_KNOWN_string 1
#define LIST_IS_KNOWN_object 1
#define LIST_IS_KNOWN_equatable 1
#define LIST_IS_KNOWN_any 1
#define LIST_IS_KNOWN(T)        MACRO_CAT2(LIST_IS_KNOWN_,T)
#if LIST_IS_KNOWN(T) == 1
#define LIST_TYPE(T)             MACRO_CAT2(LIST_TYPE_,T)
#define LIST_SELECT_TYPE(T)      LIST_TYPE(T)
#define LIST_KIND(T)             MACRO_CAT2(LIST_KIND_,T)
#define LIST_EQUAL(T,a,b)        MACRO_CAT2(LIST_EQUAL_,T)(a,b)
#else
/* Custom types must provide operator(==), e.g. type-bound or via equatable */
#define LIST_TYPE(T)             type(T)
#define LIST_SELECT_TYPE(T)      T
#define LIST_KIND(T)
#define LIST_EQUAL(T,a,b)        ((a) == (b))
#endif
#define LIST_IS_OBJECT(T)        MACRO_CAT2(LIST_IS_OBJECT_,T)
#define LIST_IS_EQUATABLE(T)     MACRO_CAT2(LIST_IS_EQUATABLE_,T)
#define LIST_IS_ANY(T)           MACRO_CAT2(LIST_IS_ANY_,T)
#define LIST_IS_STRING(T)        MACRO_CAT2(LIST_IS_STRING_,T)
#define LIST_TYPE_NAME(T)        MACRO_CAT2(list_,T)
#define LIST_MODULE_NAME(T)      MACRO_CAT2(collections_list_,T)

module LIST_MODULE_NAME(T)
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable
#ifdef LIST_MODULE_TYPE
	use LIST_MODULE_TYPE, only: T
#endif

	implicit none; private


	public :: iterator, &
			add, &
			insert, &
			remove, &
			remove_at, &
			contains, &
			at, &
			get, &
			set, &
			clear, &
			size, &
			is_empty, &
			capacity, &
			get_iterator
	
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
	type, private :: LIST_TYPE_NAME(T)_item
		LIST_TYPE(T), allocatable :: value
	end type
#endif

	type, extends(iterator), public :: LIST_TYPE_NAME(T)_iterator
	private
		class(LIST_TYPE_NAME(T)), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => LIST_TYPE_NAME(T)_iterator_move_next
		procedure, pass(this), public :: reset     => LIST_TYPE_NAME(T)_iterator_reset
		procedure, pass(lhs), private :: assign => LIST_TYPE_NAME(T)_iterator_assign
		generic :: assignment(=) => assign
		final :: LIST_TYPE_NAME(T)_iterator_finalize
	end type

	type, extends(iterable), public :: LIST_TYPE_NAME(T)
	private
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		type(LIST_TYPE_NAME(T)_item), allocatable :: items(:)
#else
		LIST_TYPE(T), allocatable :: items(:)
#endif
		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => LIST_TYPE_NAME(T)_add
		procedure, pass(this), public :: insert       => LIST_TYPE_NAME(T)_insert
		procedure, pass(this), public :: remove       => LIST_TYPE_NAME(T)_remove
		procedure, pass(this), public :: remove_at    => LIST_TYPE_NAME(T)_remove_at
		procedure, pass(this), public :: contains     => LIST_TYPE_NAME(T)_contains
		procedure, pass(this), public :: at           => LIST_TYPE_NAME(T)_at
		procedure, pass(this), public :: get          => LIST_TYPE_NAME(T)_get
		procedure, pass(this), public :: set          => LIST_TYPE_NAME(T)_set
		procedure, pass(this), public :: clear        => LIST_TYPE_NAME(T)_clear
		procedure, pass(this), public :: size         => LIST_TYPE_NAME(T)_size
		procedure, pass(this), public :: is_empty     => LIST_TYPE_NAME(T)_is_empty
		procedure, pass(this), public :: capacity     => LIST_TYPE_NAME(T)_capacity
		procedure, pass(this), public :: get_iterator => LIST_TYPE_NAME(T)_get_iterator
		final :: LIST_TYPE_NAME(T)_finalize
	end type
	
	interface add
		module procedure :: LIST_TYPE_NAME(T)_add
	end interface
	
	interface insert
		module procedure :: LIST_TYPE_NAME(T)_insert
	end interface
	
	interface remove
		module procedure :: LIST_TYPE_NAME(T)_remove
	end interface
	
	interface remove_at
		module procedure :: LIST_TYPE_NAME(T)_remove_at
	end interface
	
	interface contains
		module procedure :: LIST_TYPE_NAME(T)_contains
	end interface
	
	interface at
		module procedure :: LIST_TYPE_NAME(T)_at
	end interface
	
	interface get
		module procedure :: LIST_TYPE_NAME(T)_get
	end interface
	
	interface set
		module procedure :: LIST_TYPE_NAME(T)_set
	end interface
	
	interface clear
		module procedure :: LIST_TYPE_NAME(T)_clear
	end interface
	
	interface size
		module procedure :: LIST_TYPE_NAME(T)_size
	end interface
	
	interface is_empty
		module procedure :: LIST_TYPE_NAME(T)_is_empty
	end interface
	
	interface capacity
		module procedure :: LIST_TYPE_NAME(T)_capacity
	end interface
	
	interface get_iterator
		module procedure :: LIST_TYPE_NAME(T)_get_iterator
	end interface

	interface LIST_TYPE_NAME(T)
		module procedure :: LIST_TYPE_NAME(T)_from_array
		module procedure :: LIST_TYPE_NAME(T)_from_iterable
	end interface

contains

	function LIST_TYPE_NAME(T)_from_array(values) result(this)
#if LIST_IS_STRING(T) == 1
		character(*), intent(in) :: values(:)
#else
		LIST_TYPE(T), intent(in) :: values(:)
#endif
		type(LIST_TYPE_NAME(T)) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function


	function LIST_TYPE_NAME(T)_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(LIST_TYPE_NAME(T)) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())
#if LIST_IS_OBJECT(T) == 1
			select type (value => it%current)
			class is (object)
				call this%add(value)
			class default
				error stop macro_stringify(LIST_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#elif LIST_IS_EQUATABLE(T) == 1
			select type (value => it%current)
			class is (equatable)
				call this%add(value)
			class default
				error stop macro_stringify(LIST_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#elif LIST_IS_ANY(T) == 1
			call this%add(it%current)
#elif LIST_IS_STRING(T) == 1
			select type (value => it%current)
			type is (character(*))
				call this%add(value)
			class default
				error stop macro_stringify(LIST_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#else
			select type (value => it%current)
			type is (LIST_SELECT_TYPE(T))
				call this%add(value)
			class default
				error stop macro_stringify(LIST_TYPE_NAME(T)) // &
					": incompatible iterable element type"
			end select
#endif
		end do
	end function

	subroutine LIST_TYPE_NAME(T)_add(this,value)
		class(LIST_TYPE_NAME(T)), intent(inout) :: this
#if LIST_IS_STRING(T) == 1
		character(*), intent(in) :: value
#else
		LIST_TYPE(T), intent(in) :: value
#endif

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call LIST_TYPE_NAME(T)_grow(this)
		end if

		this%used = this%used + 1
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		allocate(this%items(this%used)%value, source=value)
#else
		this%items(this%used) = value
#endif
	end subroutine

	subroutine LIST_TYPE_NAME(T)_insert(this,index,value)
		class(LIST_TYPE_NAME(T)), intent(inout) :: this
		integer, intent(in) :: index
#if LIST_IS_STRING(T) == 1
		character(*), intent(in) :: value
#else
		LIST_TYPE(T), intent(in) :: value
#endif
		!private
		integer :: i
		
		if (index < 1 .or. index > this%used + 1) then
			error stop macro_stringify(LIST_TYPE_NAME(T)) // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call LIST_TYPE_NAME(T)_grow(this)
		end if
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		do i = this%used,index,-1
			call move_alloc(this%items(i)%value, this%items(i+1)%value)
		end do

		allocate(this%items(index)%value, source=value)
#else
		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value
#endif		
		this%used = this%used + 1
	end subroutine

	subroutine LIST_TYPE_NAME(T)_remove(this,value)
		class(LIST_TYPE_NAME(T)), intent(inout) :: this
#if LIST_IS_STRING(T) == 1
		character(*), intent(in) :: value
#else
		LIST_TYPE(T), intent(in) :: value
#endif
		!private
		integer :: i

		do i = 1,this%used		
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
			if (LIST_EQUAL(T,this%items(i)%value, value)) then
#else
			if (LIST_EQUAL(T,this%items(i), value)) then
#endif
				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine LIST_TYPE_NAME(T)_remove_at(this,index)
		class(LIST_TYPE_NAME(T)), intent(inout) :: this
		integer, intent(in) :: index
		!private
		integer :: i

		if (index < 1 .or. index > this%used) then
			error stop macro_stringify(LIST_TYPE_NAME(T)) // ": index out of bounds"
		end if
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		if (allocated(this%items(index)%value)) then
			deallocate(this%items(index)%value)
		end if

		do i = index,this%used-1
			call move_alloc(this%items(i+1)%value, this%items(i)%value)
		end do
#else
		if (index < this%used) then
			this%items(index:this%used-1) = this%items(index+1:this%used)
		end if
#endif
		this%used = this%used - 1
	end subroutine

	logical function LIST_TYPE_NAME(T)_contains(this,value)
		class(LIST_TYPE_NAME(T)), intent(in) :: this
#if LIST_IS_STRING(T) == 1
		character(*), intent(in) :: value
#else
		LIST_TYPE(T), intent(in) :: value
#endif
		!private
		integer :: i

		LIST_TYPE_NAME(T)_contains = .false.

		do i = 1,this%used
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
			if (LIST_EQUAL(T,this%items(i)%value,value)) then
#else
			if (LIST_EQUAL(T,this%items(i),value)) then
#endif
				LIST_TYPE_NAME(T)_contains = .true.
				return
			end if
		end do
	end function

	function LIST_TYPE_NAME(T)_at(this,index) result(value)
		class(LIST_TYPE_NAME(T)), target, intent(in) :: this
		integer, intent(in) :: index
		LIST_TYPE(T), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop macro_stringify(LIST_TYPE_NAME(T)) // ": index out of bounds"
		end if
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		value => this%items(index)%value
#else
		value => this%items(index)
#endif
	end function

	function LIST_TYPE_NAME(T)_get(this,index) result(value)
		class(LIST_TYPE_NAME(T)), intent(in) :: this
		integer, intent(in) :: index
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		LIST_TYPE(T), allocatable :: value
#else
		LIST_TYPE(T) :: value
#endif
		if (index < 1 .or. index > this%used) then
			error stop macro_stringify(LIST_TYPE_NAME(T)) // ": index out of bounds"
		end if

#if  LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(index)%value)
			allocate(value, source=item)
		end associate
#else
		value = this%items(index)
#endif
	end function

	subroutine LIST_TYPE_NAME(T)_set(this,index,value)
		class(LIST_TYPE_NAME(T)), intent(inout) :: this
		integer, intent(in) :: index
#if LIST_IS_STRING(T) == 1
		character(*), intent(in) :: value
#else
		LIST_TYPE(T), intent(in) :: value
#endif
		if (index < 1 .or. index > this%used) then
			error stop macro_stringify(LIST_TYPE_NAME(T)) // ": index out of bounds"
		end if
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		if (allocated(this%items(index)%value)) then
			deallocate(this%items(index)%value)
		end if

		allocate(this%items(index)%value, source=value)
#else
		this%items(index) = value
#endif
	end subroutine

	subroutine LIST_TYPE_NAME(T)_clear(this)
		class(LIST_TYPE_NAME(T)), intent(inout) :: this
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		!private
		integer :: i

		do i = 1,this%used
			if (allocated(this%items(i)%value)) deallocate(this%items(i)%value)
		end do
#endif
		this%used = 0
	end subroutine

	pure integer function LIST_TYPE_NAME(T)_size(this)
		class(LIST_TYPE_NAME(T)), intent(in) :: this

		LIST_TYPE_NAME(T)_size = this%used
	end function

	pure logical function LIST_TYPE_NAME(T)_is_empty(this)
		class(LIST_TYPE_NAME(T)), intent(in) :: this

		LIST_TYPE_NAME(T)_is_empty = this%used == 0
	end function

	pure integer function LIST_TYPE_NAME(T)_capacity(this)
		class(LIST_TYPE_NAME(T)), intent(in) :: this

		if (allocated(this%items)) then
			LIST_TYPE_NAME(T)_capacity = size(this%items)
		else
			LIST_TYPE_NAME(T)_capacity = 0
		end if
	end function

	subroutine LIST_TYPE_NAME(T)_grow(this)
		class(LIST_TYPE_NAME(T)), intent(inout) :: this
		!private	
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		type(LIST_TYPE_NAME(T)_item), allocatable :: old(:)
		integer :: i
#else
		LIST_TYPE(T), allocatable :: old(:)
#endif
		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		do i = 1,this%used
			call move_alloc(old(i)%value, this%items(i)%value)
		end do
#else
		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if
#endif
	end subroutine

	function LIST_TYPE_NAME(T)_get_iterator(this) result(it)
		class(LIST_TYPE_NAME(T)), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(LIST_TYPE_NAME(T)_iterator :: it)
		select type (it)
		type is (LIST_TYPE_NAME(T)_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function LIST_TYPE_NAME(T)_iterator_move_next(this)
		class(LIST_TYPE_NAME(T)_iterator), target, intent(inout) :: this

		LIST_TYPE_NAME(T)_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return	
#if LIST_IS_OBJECT(T) == 1 || LIST_IS_EQUATABLE(T) == 1 || LIST_IS_ANY(T) == 1 || LIST_IS_STRING(T) == 1
		this%current => this%list%items(this%index)%value
#else
		this%current => this%list%items(this%index)
#endif
		LIST_TYPE_NAME(T)_iterator_move_next = .true.
	end function

	subroutine LIST_TYPE_NAME(T)_iterator_reset(this)
		class(LIST_TYPE_NAME(T)_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine LIST_TYPE_NAME(T)_iterator_assign(lhs,rhs)
		class(LIST_TYPE_NAME(T)_iterator), intent(out) :: lhs
		type(LIST_TYPE_NAME(T)_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine LIST_TYPE_NAME(T)_iterator_finalize(this)
		type(LIST_TYPE_NAME(T)_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine LIST_TYPE_NAME(T)_finalize(this)
		type(LIST_TYPE_NAME(T)), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

/*
 * ============================================================================
 * Cleanup
 * ============================================================================
 */

#undef LIST_TYPE
#undef LIST_SELECT_TYPE
#undef LIST_IS_KNOWN
#undef LIST_KIND
#undef LIST_IS_OBJECT
#undef LIST_IS_EQUATABLE
#undef LIST_IS_ANY
#undef LIST_IS_STRING
#undef LIST_EQUAL
#undef LIST_TYPE_NAME
#undef LIST_MODULE_NAME

#undef LIST_IS_KNOWN_int8
#undef LIST_IS_KNOWN_int16
#undef LIST_IS_KNOWN_int32
#undef LIST_IS_KNOWN_int64
#undef LIST_IS_KNOWN_real32
#undef LIST_IS_KNOWN_real64
#undef LIST_IS_KNOWN_real128
#undef LIST_IS_KNOWN_complex32
#undef LIST_IS_KNOWN_complex64
#undef LIST_IS_KNOWN_complex128
#undef LIST_IS_KNOWN_logical
#undef LIST_IS_KNOWN_string
#undef LIST_IS_KNOWN_object
#undef LIST_IS_KNOWN_equatable
#undef LIST_IS_KNOWN_any
#undef LIST_TYPE_int8
#undef LIST_TYPE_int16
#undef LIST_TYPE_int32
#undef LIST_TYPE_int64
#undef LIST_TYPE_real32
#undef LIST_TYPE_real64
#undef LIST_TYPE_real128
#undef LIST_TYPE_complex32
#undef LIST_TYPE_complex64
#undef LIST_TYPE_complex128
#undef LIST_TYPE_logical
#undef LIST_TYPE_string
#undef LIST_TYPE_object
#undef LIST_TYPE_equatable
#undef LIST_TYPE_any

#undef LIST_KIND_int8
#undef LIST_KIND_int16
#undef LIST_KIND_int32
#undef LIST_KIND_int64
#undef LIST_KIND_real32
#undef LIST_KIND_real64
#undef LIST_KIND_real128
#undef LIST_KIND_complex32
#undef LIST_KIND_complex64
#undef LIST_KIND_complex128
#undef LIST_KIND_logical
#undef LIST_KIND_string
#undef LIST_KIND_object
#undef LIST_KIND_equatable
#undef LIST_KIND_any

#undef LIST_IS_OBJECT_int8
#undef LIST_IS_OBJECT_int16
#undef LIST_IS_OBJECT_int32
#undef LIST_IS_OBJECT_int64
#undef LIST_IS_OBJECT_real32
#undef LIST_IS_OBJECT_real64
#undef LIST_IS_OBJECT_real128
#undef LIST_IS_OBJECT_complex32
#undef LIST_IS_OBJECT_complex64
#undef LIST_IS_OBJECT_complex128
#undef LIST_IS_OBJECT_logical
#undef LIST_IS_OBJECT_string
#undef LIST_IS_OBJECT_object
#undef LIST_IS_OBJECT_equatable
#undef LIST_IS_OBJECT_any

#undef LIST_IS_EQUATABLE_int8
#undef LIST_IS_EQUATABLE_int16
#undef LIST_IS_EQUATABLE_int32
#undef LIST_IS_EQUATABLE_int64
#undef LIST_IS_EQUATABLE_real32
#undef LIST_IS_EQUATABLE_real64
#undef LIST_IS_EQUATABLE_real128
#undef LIST_IS_EQUATABLE_complex32
#undef LIST_IS_EQUATABLE_complex64
#undef LIST_IS_EQUATABLE_complex128
#undef LIST_IS_EQUATABLE_logical
#undef LIST_IS_EQUATABLE_string
#undef LIST_IS_EQUATABLE_object
#undef LIST_IS_EQUATABLE_equatable
#undef LIST_IS_EQUATABLE_any

#undef LIST_IS_ANY_int8
#undef LIST_IS_ANY_int16
#undef LIST_IS_ANY_int32
#undef LIST_IS_ANY_int64
#undef LIST_IS_ANY_real32
#undef LIST_IS_ANY_real64
#undef LIST_IS_ANY_real128
#undef LIST_IS_ANY_complex32
#undef LIST_IS_ANY_complex64
#undef LIST_IS_ANY_complex128
#undef LIST_IS_ANY_logical
#undef LIST_IS_ANY_string
#undef LIST_IS_ANY_object
#undef LIST_IS_ANY_equatable
#undef LIST_IS_ANY_any

#undef LIST_IS_STRING_int8
#undef LIST_IS_STRING_int16
#undef LIST_IS_STRING_int32
#undef LIST_IS_STRING_int64
#undef LIST_IS_STRING_real32
#undef LIST_IS_STRING_real64
#undef LIST_IS_STRING_real128
#undef LIST_IS_STRING_complex32
#undef LIST_IS_STRING_complex64
#undef LIST_IS_STRING_complex128
#undef LIST_IS_STRING_logical
#undef LIST_IS_STRING_string
#undef LIST_IS_STRING_object
#undef LIST_IS_STRING_equatable
#undef LIST_IS_STRING_any

#undef LIST_EQUAL_int8
#undef LIST_EQUAL_int16
#undef LIST_EQUAL_int32
#undef LIST_EQUAL_int64
#undef LIST_EQUAL_real32
#undef LIST_EQUAL_real64
#undef LIST_EQUAL_real128
#undef LIST_EQUAL_complex32
#undef LIST_EQUAL_complex64
#undef LIST_EQUAL_complex128
#undef LIST_EQUAL_logical
#undef LIST_EQUAL_string
#undef LIST_EQUAL_object
#undef LIST_EQUAL_equatable
#undef LIST_EQUAL_any

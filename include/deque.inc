/*
 * collections_deque.inc
 *
 * Generate one concrete deque implementation.
 *
 * Usage:
 *
 * #define T int32
 * #include "deque.inc"
 * #undef T
 *
 * #define T real64
 * #include "deque.inc"
 * #undef T
 *
 * #define T string
 * #include "deque.inc"
 * #undef T
 *
 * #define T object
 * #include "deque.inc"
 * #undef T
 *
 * #define T equatable
 * #include "deque.inc"
 * #undef T
 *
 * #define T any
 * #include "deque.inc"
 * #undef T
 * !Or for a custom type
 * #define T my_type
 * #define DEQUE_MODULE_TYPE my_type_m 
 * #include "deque.inc"
 * #undef DEQUE_MODULE_TYPE
 * #undef T
 */
#ifndef T
#error "T must be defined before including deque.inc"
#endif
#include "macro.inc"
/*
 * ============================================================================
 * TYPE
 * ============================================================================
 */
#define DEQUE_TYPE_int8          integer(i1)
#define DEQUE_TYPE_int16         integer(i2)
#define DEQUE_TYPE_int32         integer(i4)
#define DEQUE_TYPE_int64         integer(i8)
#define DEQUE_TYPE_real32        real(r4)
#define DEQUE_TYPE_real64        real(r8)
#define DEQUE_TYPE_real128       real(r16)
#define DEQUE_TYPE_complex32     complex(r4)
#define DEQUE_TYPE_complex64     complex(r8)
#define DEQUE_TYPE_complex128    complex(r16)
#define DEQUE_TYPE_logical       logical
#define DEQUE_TYPE_string        character(:)
#define DEQUE_TYPE_object        class(object)
#define DEQUE_TYPE_equatable     class(equatable)
#define DEQUE_TYPE_any           class(*)
/*
 * ============================================================================
 * KIND
 * ============================================================================
 */
#define DEQUE_KIND_int8          i1
#define DEQUE_KIND_int16         i2
#define DEQUE_KIND_int32         i4
#define DEQUE_KIND_int64         i8
#define DEQUE_KIND_real32        r4
#define DEQUE_KIND_real64        r8
#define DEQUE_KIND_real128       r16
#define DEQUE_KIND_complex32     r4
#define DEQUE_KIND_complex64     r8
#define DEQUE_KIND_complex128    r16
#define DEQUE_KIND_logical
#define DEQUE_KIND_string
#define DEQUE_KIND_object
#define DEQUE_KIND_equatable
#define DEQUE_KIND_any
/*
 * ============================================================================
 * DISPATCH
 * ============================================================================
 */
#define DEQUE_IS_OBJECT_int8       0
#define DEQUE_IS_OBJECT_int16      0
#define DEQUE_IS_OBJECT_int32      0
#define DEQUE_IS_OBJECT_int64      0
#define DEQUE_IS_OBJECT_real32     0
#define DEQUE_IS_OBJECT_real64     0
#define DEQUE_IS_OBJECT_real128    0
#define DEQUE_IS_OBJECT_complex32  0
#define DEQUE_IS_OBJECT_complex64  0
#define DEQUE_IS_OBJECT_complex128 0
#define DEQUE_IS_OBJECT_logical    0
#define DEQUE_IS_OBJECT_string     0
#define DEQUE_IS_OBJECT_object     1
#define DEQUE_IS_OBJECT_equatable  0
#define DEQUE_IS_OBJECT_any        0
#define DEQUE_IS_EQUATABLE_int8       0
#define DEQUE_IS_EQUATABLE_int16      0
#define DEQUE_IS_EQUATABLE_int32      0
#define DEQUE_IS_EQUATABLE_int64      0
#define DEQUE_IS_EQUATABLE_real32     0
#define DEQUE_IS_EQUATABLE_real64     0
#define DEQUE_IS_EQUATABLE_real128    0
#define DEQUE_IS_EQUATABLE_complex32  0
#define DEQUE_IS_EQUATABLE_complex64  0
#define DEQUE_IS_EQUATABLE_complex128 0
#define DEQUE_IS_EQUATABLE_logical    0
#define DEQUE_IS_EQUATABLE_string     0
#define DEQUE_IS_EQUATABLE_object     0
#define DEQUE_IS_EQUATABLE_equatable  1
#define DEQUE_IS_EQUATABLE_any        0
#define DEQUE_IS_ANY_int8       0
#define DEQUE_IS_ANY_int16      0
#define DEQUE_IS_ANY_int32      0
#define DEQUE_IS_ANY_int64      0
#define DEQUE_IS_ANY_real32     0
#define DEQUE_IS_ANY_real64     0
#define DEQUE_IS_ANY_real128    0
#define DEQUE_IS_ANY_complex32  0
#define DEQUE_IS_ANY_complex64  0
#define DEQUE_IS_ANY_complex128 0
#define DEQUE_IS_ANY_logical    0
#define DEQUE_IS_ANY_string     0
#define DEQUE_IS_ANY_object     0
#define DEQUE_IS_ANY_equatable  0
#define DEQUE_IS_ANY_any        1
#define DEQUE_IS_STRING_int8       0
#define DEQUE_IS_STRING_int16      0
#define DEQUE_IS_STRING_int32      0
#define DEQUE_IS_STRING_int64      0
#define DEQUE_IS_STRING_real32     0
#define DEQUE_IS_STRING_real64     0
#define DEQUE_IS_STRING_real128    0
#define DEQUE_IS_STRING_complex32  0
#define DEQUE_IS_STRING_complex64  0
#define DEQUE_IS_STRING_complex128 0
#define DEQUE_IS_STRING_logical    0
#define DEQUE_IS_STRING_string     1
#define DEQUE_IS_STRING_object     0
#define DEQUE_IS_STRING_equatable  0
#define DEQUE_IS_STRING_any        0
/*
 * ============================================================================
 * HELPERS
 * ============================================================================
 */
/* Known type tokens */
#define DEQUE_IS_KNOWN_int8 1
#define DEQUE_IS_KNOWN_int16 1
#define DEQUE_IS_KNOWN_int32 1
#define DEQUE_IS_KNOWN_int64 1
#define DEQUE_IS_KNOWN_real32 1
#define DEQUE_IS_KNOWN_real64 1
#define DEQUE_IS_KNOWN_real128 1
#define DEQUE_IS_KNOWN_complex32 1
#define DEQUE_IS_KNOWN_complex64 1
#define DEQUE_IS_KNOWN_complex128 1
#define DEQUE_IS_KNOWN_logical 1
#define DEQUE_IS_KNOWN_string 1
#define DEQUE_IS_KNOWN_object 1
#define DEQUE_IS_KNOWN_equatable 1
#define DEQUE_IS_KNOWN_any 1
#define DEQUE_IS_KNOWN(T) MACRO_CAT2(DEQUE_IS_KNOWN_,T)
#if DEQUE_IS_KNOWN(T) == 1
#define DEQUE_TYPE(T)             MACRO_CAT2(DEQUE_TYPE_,T)
#define DEQUE_SELECT_TYPE(T)      DEQUE_TYPE(T)
#define DEQUE_KIND(T)             MACRO_CAT2(DEQUE_KIND_,T)
#else
#define DEQUE_TYPE(T)             type(T)
#define DEQUE_SELECT_TYPE(T)      T
#define DEQUE_KIND(T)
#endif
#define DEQUE_IS_OBJECT(T)        MACRO_CAT2(DEQUE_IS_OBJECT_,T)
#define DEQUE_IS_EQUATABLE(T)     MACRO_CAT2(DEQUE_IS_EQUATABLE_,T)
#define DEQUE_IS_ANY(T)           MACRO_CAT2(DEQUE_IS_ANY_,T)
#define DEQUE_IS_STRING(T)        MACRO_CAT2(DEQUE_IS_STRING_,T)
#define DEQUE_TYPE_NAME(T)        MACRO_CAT2(deque_,T)
#define DEQUE_MODULE_NAME(T)      MACRO_CAT2(collections_deque_,T)

module DEQUE_MODULE_NAME(T)
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable
#ifdef DEQUE_MODULE_TYPE
	use DEQUE_MODULE_TYPE, only: T
#endif
    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
    type, private :: DEQUE_TYPE_NAME(T)_item
        DEQUE_TYPE(T), allocatable :: value
    end type
#endif
    type, extends(iterator), public :: DEQUE_TYPE_NAME(T)_iterator
    private
        class(DEQUE_TYPE_NAME(T)), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => DEQUE_TYPE_NAME(T)_iterator_move_next
        procedure, pass(this), public :: reset     => DEQUE_TYPE_NAME(T)_iterator_reset
        procedure, pass(lhs), private :: assign => DEQUE_TYPE_NAME(T)_iterator_assign
        generic :: assignment(=) => assign
        final :: DEQUE_TYPE_NAME(T)_iterator_finalize
    end type
    type, extends(iterable), public :: DEQUE_TYPE_NAME(T)
    private
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
        type(DEQUE_TYPE_NAME(T)_item), allocatable :: items(:)
#else
        DEQUE_TYPE(T), allocatable :: items(:)
#endif
        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => DEQUE_TYPE_NAME(T)_push_front
        procedure, pass(this), public :: push_back   => DEQUE_TYPE_NAME(T)_push_back
        procedure, pass(this), public :: pop_front   => DEQUE_TYPE_NAME(T)_pop_front
        procedure, pass(this), public :: pop_back    => DEQUE_TYPE_NAME(T)_pop_back
        procedure, pass(this), public :: peek_front  => DEQUE_TYPE_NAME(T)_peek_front
        procedure, pass(this), public :: peek_back   => DEQUE_TYPE_NAME(T)_peek_back
        procedure, pass(this), public :: clear       => DEQUE_TYPE_NAME(T)_clear
        procedure, pass(this), public :: size        => DEQUE_TYPE_NAME(T)_size
        procedure, pass(this), public :: is_empty    => DEQUE_TYPE_NAME(T)_is_empty
        procedure, pass(this), public :: capacity    => DEQUE_TYPE_NAME(T)_capacity
        procedure, pass(this), public :: get_iterator => DEQUE_TYPE_NAME(T)_get_iterator
        final :: DEQUE_TYPE_NAME(T)_finalize
    end type
    interface push_front  
        module procedure :: DEQUE_TYPE_NAME(T)_push_front
    end interface
    interface push_back
        module procedure :: DEQUE_TYPE_NAME(T)_push_back
    end interface
    interface pop_front
        module procedure :: DEQUE_TYPE_NAME(T)_pop_front
    end interface
    interface pop_back
        module procedure :: DEQUE_TYPE_NAME(T)_pop_back
    end interface
    interface peek_front
        module procedure :: DEQUE_TYPE_NAME(T)_peek_front
    end interface
    interface peek_back
        module procedure :: DEQUE_TYPE_NAME(T)_peek_back
    end interface
    interface clear
        module procedure :: DEQUE_TYPE_NAME(T)_clear
    end interface
    interface size
        module procedure :: DEQUE_TYPE_NAME(T)_size
    end interface
    interface is_empty
        module procedure :: DEQUE_TYPE_NAME(T)_is_empty
    end interface
    interface capacity
        module procedure :: DEQUE_TYPE_NAME(T)_capacity
    end interface
    interface get_iterator
        module procedure :: DEQUE_TYPE_NAME(T)_get_iterator
    end interface
    interface DEQUE_TYPE_NAME(T)
        module procedure :: DEQUE_TYPE_NAME(T)_from_array
        module procedure :: DEQUE_TYPE_NAME(T)_from_iterable
    end interface
contains
    function DEQUE_TYPE_NAME(T)_from_array(values) result(this)
#if DEQUE_IS_STRING(T) == 1
        character(*), intent(in) :: values(:)
#else
        DEQUE_TYPE(T), intent(in) :: values(:)
#endif
        type(DEQUE_TYPE_NAME(T)) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function DEQUE_TYPE_NAME(T)_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(DEQUE_TYPE_NAME(T)) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())
#if DEQUE_IS_STRING(T) == 1
            select type (value => it%current)
            type is (character(*))
                call this%push_back(value)
            class default
                error stop macro_stringify(DEQUE_TYPE_NAME(T)) // &
                    ": incompatible element type"
            end select
#elif DEQUE_IS_OBJECT(T) == 1
            select type (value => it%current)
            class is (object)
                call this%push_back(value)
            class default
                error stop macro_stringify(DEQUE_TYPE_NAME(T)) // &
                    ": incompatible element type"
            end select
#elif DEQUE_IS_EQUATABLE(T) == 1
            select type (value => it%current)
            class is (equatable)
                call this%push_back(value)
            class default
                error stop macro_stringify(DEQUE_TYPE_NAME(T)) // &
                    ": incompatible element type"
            end select
#elif DEQUE_IS_ANY(T) == 1
            call this%push_back(it%current)
#else
            select type (value => it%current)
            type is (DEQUE_SELECT_TYPE(T))
                call this%push_back(value)
            class default
                error stop macro_stringify(DEQUE_TYPE_NAME(T)) // &
                    ": incompatible element type"
            end select
#endif
        end do
    end function
    subroutine DEQUE_TYPE_NAME(T)_push_front(this,value)
        class(DEQUE_TYPE_NAME(T)), intent(inout) :: this
#if DEQUE_IS_STRING(T) == 1
        character(*), intent(in) :: value
#else
        DEQUE_TYPE(T), intent(in) :: value
#endif
        !private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call DEQUE_TYPE_NAME(T)_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
        allocate(this%items(this%head)%value,source=value)
#else
        this%items(this%head) = value
#endif
        this%used = this%used + 1
    end subroutine
    subroutine DEQUE_TYPE_NAME(T)_push_back(this,value)
        class(DEQUE_TYPE_NAME(T)), intent(inout) :: this
#if DEQUE_IS_STRING(T) == 1
        character(*), intent(in) :: value
#else
        DEQUE_TYPE(T), intent(in) :: value
#endif
        !private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call DEQUE_TYPE_NAME(T)_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
        allocate(this%items(index)%value,source=value)
#else
        this%items(index) = value
#endif
        this%used = this%used + 1
    end subroutine
    function DEQUE_TYPE_NAME(T)_pop_front(this) result(value)
        class(DEQUE_TYPE_NAME(T)), intent(inout) :: this
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
        DEQUE_TYPE(T), allocatable :: value
#else
        DEQUE_TYPE(T) :: value
#endif
        !private
        integer :: capacity
        if (this%used == 0) then
            error stop macro_stringify(DEQUE_TYPE_NAME(T)) // ": deque is empty"
        end if
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_STRING(T) == 1
        call move_alloc(this%items(this%head)%value, value)
#elif DEQUE_IS_ANY(T) == 1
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
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function DEQUE_TYPE_NAME(T)_pop_back(this) result(value)
        class(DEQUE_TYPE_NAME(T)), intent(inout) :: this
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
        DEQUE_TYPE(T), allocatable :: value
#else
        DEQUE_TYPE(T) :: value
#endif
        !private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop macro_stringify(DEQUE_TYPE_NAME(T)) // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_STRING(T) == 1
        call move_alloc(this%items(index)%value, value)
#elif DEQUE_IS_ANY(T) == 1
        if (allocated(this%items(index)%value)) then
            select type (v => this%items(index)%value)
            type is (character(*))
                allocate(value, source = v)
                deallocate(this%items(index)%value)
            class default
                call move_alloc(this%items(index)%value, value)
            end select
        end if
#else
        value = this%items(index)
#endif
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function DEQUE_TYPE_NAME(T)_peek_front(this) result(value)
        class(DEQUE_TYPE_NAME(T)), intent(in) :: this
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
        DEQUE_TYPE(T), allocatable :: value
#else
        DEQUE_TYPE(T) :: value
#endif
        if (this%used == 0) then
            error stop macro_stringify(DEQUE_TYPE_NAME(T)) // ": deque is empty"
        end if
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
        ! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
        associate (item => this%items(this%head)%value)
            allocate(value, source=item)
        end associate
#else
        value = this%items(this%head)
#endif
    end function
    function DEQUE_TYPE_NAME(T)_peek_back(this) result(value)
        class(DEQUE_TYPE_NAME(T)), intent(in) :: this
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
        DEQUE_TYPE(T), allocatable :: value
#else
        DEQUE_TYPE(T) :: value
#endif
        !private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop macro_stringify(DEQUE_TYPE_NAME(T)) // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
        ! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
        associate (item => this%items(index)%value)
            allocate(value, source=item)
        end associate
#else
        value = this%items(index)
#endif
    end function
    subroutine DEQUE_TYPE_NAME(T)_clear(this)
        class(DEQUE_TYPE_NAME(T)), intent(inout) :: this
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
        !private
        integer :: i
        integer :: index
        integer :: capacity
        if (this%used > 0) then
            capacity = size(this%items)
            do i = 1,this%used
                index = modulo(this%head + i - 2,capacity) + 1
                if (allocated(this%items(index)%value)) then
                    deallocate(this%items(index)%value)
                end if
            end do
        end if
#endif
        this%used = 0
        this%head = 1
    end subroutine
    pure integer function DEQUE_TYPE_NAME(T)_size(this)
        class(DEQUE_TYPE_NAME(T)), intent(in) :: this
        DEQUE_TYPE_NAME(T)_size = this%used
    end function
    pure logical function DEQUE_TYPE_NAME(T)_is_empty(this)
        class(DEQUE_TYPE_NAME(T)), intent(in) :: this
        DEQUE_TYPE_NAME(T)_is_empty = this%used == 0
    end function
    pure integer function DEQUE_TYPE_NAME(T)_capacity(this)
        class(DEQUE_TYPE_NAME(T)), intent(in) :: this
        if (allocated(this%items)) then
            DEQUE_TYPE_NAME(T)_capacity = size(this%items)
        else
            DEQUE_TYPE_NAME(T)_capacity = 0
        end if
    end function
    subroutine DEQUE_TYPE_NAME(T)_grow(this)
        class(DEQUE_TYPE_NAME(T)), intent(inout) :: this
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
        type(DEQUE_TYPE_NAME(T)_item), allocatable :: old(:)
#else
        DEQUE_TYPE(T), allocatable :: old(:)
#endif
        !private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
            call move_alloc(old(index)%value,this%items(i)%value)
#else
            this%items(i) = old(index)
#endif
        end do
        this%head = 1
    end subroutine
    function DEQUE_TYPE_NAME(T)_get_iterator(this) result(it)
        class(DEQUE_TYPE_NAME(T)), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(DEQUE_TYPE_NAME(T)_iterator::it)
        select type(it)
        type is (DEQUE_TYPE_NAME(T)_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function DEQUE_TYPE_NAME(T)_iterator_move_next(this)
        class(DEQUE_TYPE_NAME(T)_iterator), target, intent(inout) :: this
        integer :: capacity
        DEQUE_TYPE_NAME(T)_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)
#if DEQUE_IS_OBJECT(T) == 1 || DEQUE_IS_EQUATABLE(T) == 1 || DEQUE_IS_ANY(T) == 1 || DEQUE_IS_STRING(T) == 1
            this%current => this%deque%items(this%index)%value
#else
            this%current => this%deque%items(this%index)
#endif
        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        DEQUE_TYPE_NAME(T)_iterator_move_next = .true.
    end function
    subroutine DEQUE_TYPE_NAME(T)_iterator_reset(this)
        class(DEQUE_TYPE_NAME(T)_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine DEQUE_TYPE_NAME(T)_iterator_assign(lhs,rhs)
        class(DEQUE_TYPE_NAME(T)_iterator), intent(out) :: lhs
        type(DEQUE_TYPE_NAME(T)_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine DEQUE_TYPE_NAME(T)_iterator_finalize(this)
        type(DEQUE_TYPE_NAME(T)_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine DEQUE_TYPE_NAME(T)_finalize(this)
        type(DEQUE_TYPE_NAME(T)), intent(inout) :: this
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
#undef DEQUE_TYPE
#undef DEQUE_SELECT_TYPE
#undef DEQUE_IS_KNOWN
#undef DEQUE_KIND
#undef DEQUE_IS_OBJECT
#undef DEQUE_IS_EQUATABLE
#undef DEQUE_IS_ANY
#undef DEQUE_IS_STRING
#undef DEQUE_TYPE_NAME
#undef DEQUE_MODULE_NAME
#undef DEQUE_IS_KNOWN_int8
#undef DEQUE_IS_KNOWN_int16
#undef DEQUE_IS_KNOWN_int32
#undef DEQUE_IS_KNOWN_int64
#undef DEQUE_IS_KNOWN_real32
#undef DEQUE_IS_KNOWN_real64
#undef DEQUE_IS_KNOWN_real128
#undef DEQUE_IS_KNOWN_complex32
#undef DEQUE_IS_KNOWN_complex64
#undef DEQUE_IS_KNOWN_complex128
#undef DEQUE_IS_KNOWN_logical
#undef DEQUE_IS_KNOWN_string
#undef DEQUE_IS_KNOWN_object
#undef DEQUE_IS_KNOWN_equatable
#undef DEQUE_IS_KNOWN_any
#undef DEQUE_TYPE_int8
#undef DEQUE_TYPE_int16
#undef DEQUE_TYPE_int32
#undef DEQUE_TYPE_int64
#undef DEQUE_TYPE_real32
#undef DEQUE_TYPE_real64
#undef DEQUE_TYPE_real128
#undef DEQUE_TYPE_complex32
#undef DEQUE_TYPE_complex64
#undef DEQUE_TYPE_complex128
#undef DEQUE_TYPE_logical
#undef DEQUE_TYPE_string
#undef DEQUE_TYPE_object
#undef DEQUE_TYPE_equatable
#undef DEQUE_TYPE_any
#undef DEQUE_KIND_int8
#undef DEQUE_KIND_int16
#undef DEQUE_KIND_int32
#undef DEQUE_KIND_int64
#undef DEQUE_KIND_real32
#undef DEQUE_KIND_real64
#undef DEQUE_KIND_real128
#undef DEQUE_KIND_complex32
#undef DEQUE_KIND_complex64
#undef DEQUE_KIND_complex128
#undef DEQUE_KIND_logical
#undef DEQUE_KIND_string
#undef DEQUE_KIND_object
#undef DEQUE_KIND_equatable
#undef DEQUE_KIND_any
#undef DEQUE_IS_OBJECT_int8
#undef DEQUE_IS_OBJECT_int16
#undef DEQUE_IS_OBJECT_int32
#undef DEQUE_IS_OBJECT_int64
#undef DEQUE_IS_OBJECT_real32
#undef DEQUE_IS_OBJECT_real64
#undef DEQUE_IS_OBJECT_real128
#undef DEQUE_IS_OBJECT_complex32
#undef DEQUE_IS_OBJECT_complex64
#undef DEQUE_IS_OBJECT_complex128
#undef DEQUE_IS_OBJECT_logical
#undef DEQUE_IS_OBJECT_string
#undef DEQUE_IS_OBJECT_object
#undef DEQUE_IS_OBJECT_equatable
#undef DEQUE_IS_OBJECT_any
#undef DEQUE_IS_EQUATABLE_int8
#undef DEQUE_IS_EQUATABLE_int16
#undef DEQUE_IS_EQUATABLE_int32
#undef DEQUE_IS_EQUATABLE_int64
#undef DEQUE_IS_EQUATABLE_real32
#undef DEQUE_IS_EQUATABLE_real64
#undef DEQUE_IS_EQUATABLE_real128
#undef DEQUE_IS_EQUATABLE_complex32
#undef DEQUE_IS_EQUATABLE_complex64
#undef DEQUE_IS_EQUATABLE_complex128
#undef DEQUE_IS_EQUATABLE_logical
#undef DEQUE_IS_EQUATABLE_string
#undef DEQUE_IS_EQUATABLE_object
#undef DEQUE_IS_EQUATABLE_equatable
#undef DEQUE_IS_EQUATABLE_any
#undef DEQUE_IS_ANY_int8
#undef DEQUE_IS_ANY_int16
#undef DEQUE_IS_ANY_int32
#undef DEQUE_IS_ANY_int64
#undef DEQUE_IS_ANY_real32
#undef DEQUE_IS_ANY_real64
#undef DEQUE_IS_ANY_real128
#undef DEQUE_IS_ANY_complex32
#undef DEQUE_IS_ANY_complex64
#undef DEQUE_IS_ANY_complex128
#undef DEQUE_IS_ANY_logical
#undef DEQUE_IS_ANY_string
#undef DEQUE_IS_ANY_object
#undef DEQUE_IS_ANY_equatable
#undef DEQUE_IS_ANY_any
#undef DEQUE_IS_STRING_int8
#undef DEQUE_IS_STRING_int16
#undef DEQUE_IS_STRING_int32
#undef DEQUE_IS_STRING_int64
#undef DEQUE_IS_STRING_real32
#undef DEQUE_IS_STRING_real64
#undef DEQUE_IS_STRING_real128
#undef DEQUE_IS_STRING_complex32
#undef DEQUE_IS_STRING_complex64
#undef DEQUE_IS_STRING_complex128
#undef DEQUE_IS_STRING_logical
#undef DEQUE_IS_STRING_string
#undef DEQUE_IS_STRING_object
#undef DEQUE_IS_STRING_equatable
#undef DEQUE_IS_STRING_any
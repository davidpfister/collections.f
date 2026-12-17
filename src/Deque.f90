! Generated from include/Deque.t90 by tools/Update-Collections.ps1.
! Do not edit: change the template and regenerate.

module collections_deque_int8
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_int8_iterator
    private
        class(deque_int8), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_int8_iterator_move_next
        procedure, pass(this), public :: reset     => deque_int8_iterator_reset
        procedure, pass(lhs), private :: assign => deque_int8_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_int8_iterator_finalize
    end type
    type, extends(iterable), public :: deque_int8
    private

        integer(i1), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_int8_push_front
        procedure, pass(this), public :: push_back   => deque_int8_push_back
        procedure, pass(this), public :: pop_front   => deque_int8_pop_front
        procedure, pass(this), public :: pop_back    => deque_int8_pop_back
        procedure, pass(this), public :: peek_front  => deque_int8_peek_front
        procedure, pass(this), public :: peek_back   => deque_int8_peek_back
        procedure, pass(this), public :: clear       => deque_int8_clear
        procedure, pass(this), public :: size        => deque_int8_size
        procedure, pass(this), public :: is_empty    => deque_int8_is_empty
        procedure, pass(this), public :: capacity    => deque_int8_capacity
        procedure, pass(this), public :: get_iterator => deque_int8_get_iterator
        final :: deque_int8_finalize
    end type
    interface push_front
        module procedure :: deque_int8_push_front
    end interface
    interface push_back
        module procedure :: deque_int8_push_back
    end interface
    interface pop_front
        module procedure :: deque_int8_pop_front
    end interface
    interface pop_back
        module procedure :: deque_int8_pop_back
    end interface
    interface peek_front
        module procedure :: deque_int8_peek_front
    end interface
    interface peek_back
        module procedure :: deque_int8_peek_back
    end interface
    interface clear
        module procedure :: deque_int8_clear
    end interface
    interface size
        module procedure :: deque_int8_size
    end interface
    interface is_empty
        module procedure :: deque_int8_is_empty
    end interface
    interface capacity
        module procedure :: deque_int8_capacity
    end interface
    interface get_iterator
        module procedure :: deque_int8_get_iterator
    end interface
    interface deque_int8
        module procedure :: deque_int8_from_array
        module procedure :: deque_int8_from_iterable
    end interface
contains
    function deque_int8_from_array(values) result(this)

        integer(i1), intent(in) :: values(:)

        type(deque_int8) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_int8_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_int8) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (integer(i1))
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_int8_push_front(this,value)
        class(deque_int8), intent(inout) :: this

        integer(i1), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_int8_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_int8_push_back(this,value)
        class(deque_int8), intent(inout) :: this

        integer(i1), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_int8_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_int8_pop_front(this) result(value)
        class(deque_int8), intent(inout) :: this

        integer(i1) :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_int8_pop_back(this) result(value)
        class(deque_int8), intent(inout) :: this

        integer(i1) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_int8_peek_front(this) result(value)
        class(deque_int8), intent(in) :: this

        integer(i1) :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_int8_peek_back(this) result(value)
        class(deque_int8), intent(in) :: this

        integer(i1) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

    end function
    subroutine deque_int8_clear(this)
        class(deque_int8), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_int8_size(this)
        class(deque_int8), intent(in) :: this
        deque_int8_size = this%used
    end function
    pure logical function deque_int8_is_empty(this)
        class(deque_int8), intent(in) :: this
        deque_int8_is_empty = this%used == 0
    end function
    pure integer function deque_int8_capacity(this)
        class(deque_int8), intent(in) :: this
        if (allocated(this%items)) then
            deque_int8_capacity = size(this%items)
        else
            deque_int8_capacity = 0
        end if
    end function
    subroutine deque_int8_grow(this)
        class(deque_int8), intent(inout) :: this

        integer(i1), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            this%items(i) = old(index)

        end do
        this%head = 1
    end subroutine
    function deque_int8_get_iterator(this) result(it)
        class(deque_int8), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_int8_iterator::it)
        select type(it)
        type is (deque_int8_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_int8_iterator_move_next(this)
        class(deque_int8_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_int8_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_int8_iterator_move_next = .true.
    end function
    subroutine deque_int8_iterator_reset(this)
        class(deque_int8_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_int8_iterator_assign(lhs,rhs)
        class(deque_int8_iterator), intent(out) :: lhs
        type(deque_int8_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_int8_iterator_finalize(this)
        type(deque_int8_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_int8_finalize(this)
        type(deque_int8), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_deque_int16
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_int16_iterator
    private
        class(deque_int16), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_int16_iterator_move_next
        procedure, pass(this), public :: reset     => deque_int16_iterator_reset
        procedure, pass(lhs), private :: assign => deque_int16_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_int16_iterator_finalize
    end type
    type, extends(iterable), public :: deque_int16
    private

        integer(i2), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_int16_push_front
        procedure, pass(this), public :: push_back   => deque_int16_push_back
        procedure, pass(this), public :: pop_front   => deque_int16_pop_front
        procedure, pass(this), public :: pop_back    => deque_int16_pop_back
        procedure, pass(this), public :: peek_front  => deque_int16_peek_front
        procedure, pass(this), public :: peek_back   => deque_int16_peek_back
        procedure, pass(this), public :: clear       => deque_int16_clear
        procedure, pass(this), public :: size        => deque_int16_size
        procedure, pass(this), public :: is_empty    => deque_int16_is_empty
        procedure, pass(this), public :: capacity    => deque_int16_capacity
        procedure, pass(this), public :: get_iterator => deque_int16_get_iterator
        final :: deque_int16_finalize
    end type
    interface push_front
        module procedure :: deque_int16_push_front
    end interface
    interface push_back
        module procedure :: deque_int16_push_back
    end interface
    interface pop_front
        module procedure :: deque_int16_pop_front
    end interface
    interface pop_back
        module procedure :: deque_int16_pop_back
    end interface
    interface peek_front
        module procedure :: deque_int16_peek_front
    end interface
    interface peek_back
        module procedure :: deque_int16_peek_back
    end interface
    interface clear
        module procedure :: deque_int16_clear
    end interface
    interface size
        module procedure :: deque_int16_size
    end interface
    interface is_empty
        module procedure :: deque_int16_is_empty
    end interface
    interface capacity
        module procedure :: deque_int16_capacity
    end interface
    interface get_iterator
        module procedure :: deque_int16_get_iterator
    end interface
    interface deque_int16
        module procedure :: deque_int16_from_array
        module procedure :: deque_int16_from_iterable
    end interface
contains
    function deque_int16_from_array(values) result(this)

        integer(i2), intent(in) :: values(:)

        type(deque_int16) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_int16_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_int16) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (integer(i2))
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_int16_push_front(this,value)
        class(deque_int16), intent(inout) :: this

        integer(i2), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_int16_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_int16_push_back(this,value)
        class(deque_int16), intent(inout) :: this

        integer(i2), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_int16_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_int16_pop_front(this) result(value)
        class(deque_int16), intent(inout) :: this

        integer(i2) :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_int16_pop_back(this) result(value)
        class(deque_int16), intent(inout) :: this

        integer(i2) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_int16_peek_front(this) result(value)
        class(deque_int16), intent(in) :: this

        integer(i2) :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_int16_peek_back(this) result(value)
        class(deque_int16), intent(in) :: this

        integer(i2) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

    end function
    subroutine deque_int16_clear(this)
        class(deque_int16), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_int16_size(this)
        class(deque_int16), intent(in) :: this
        deque_int16_size = this%used
    end function
    pure logical function deque_int16_is_empty(this)
        class(deque_int16), intent(in) :: this
        deque_int16_is_empty = this%used == 0
    end function
    pure integer function deque_int16_capacity(this)
        class(deque_int16), intent(in) :: this
        if (allocated(this%items)) then
            deque_int16_capacity = size(this%items)
        else
            deque_int16_capacity = 0
        end if
    end function
    subroutine deque_int16_grow(this)
        class(deque_int16), intent(inout) :: this

        integer(i2), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            this%items(i) = old(index)

        end do
        this%head = 1
    end subroutine
    function deque_int16_get_iterator(this) result(it)
        class(deque_int16), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_int16_iterator::it)
        select type(it)
        type is (deque_int16_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_int16_iterator_move_next(this)
        class(deque_int16_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_int16_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_int16_iterator_move_next = .true.
    end function
    subroutine deque_int16_iterator_reset(this)
        class(deque_int16_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_int16_iterator_assign(lhs,rhs)
        class(deque_int16_iterator), intent(out) :: lhs
        type(deque_int16_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_int16_iterator_finalize(this)
        type(deque_int16_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_int16_finalize(this)
        type(deque_int16), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_deque_int32
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_int32_iterator
    private
        class(deque_int32), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_int32_iterator_move_next
        procedure, pass(this), public :: reset     => deque_int32_iterator_reset
        procedure, pass(lhs), private :: assign => deque_int32_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_int32_iterator_finalize
    end type
    type, extends(iterable), public :: deque_int32
    private

        integer(i4), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_int32_push_front
        procedure, pass(this), public :: push_back   => deque_int32_push_back
        procedure, pass(this), public :: pop_front   => deque_int32_pop_front
        procedure, pass(this), public :: pop_back    => deque_int32_pop_back
        procedure, pass(this), public :: peek_front  => deque_int32_peek_front
        procedure, pass(this), public :: peek_back   => deque_int32_peek_back
        procedure, pass(this), public :: clear       => deque_int32_clear
        procedure, pass(this), public :: size        => deque_int32_size
        procedure, pass(this), public :: is_empty    => deque_int32_is_empty
        procedure, pass(this), public :: capacity    => deque_int32_capacity
        procedure, pass(this), public :: get_iterator => deque_int32_get_iterator
        final :: deque_int32_finalize
    end type
    interface push_front
        module procedure :: deque_int32_push_front
    end interface
    interface push_back
        module procedure :: deque_int32_push_back
    end interface
    interface pop_front
        module procedure :: deque_int32_pop_front
    end interface
    interface pop_back
        module procedure :: deque_int32_pop_back
    end interface
    interface peek_front
        module procedure :: deque_int32_peek_front
    end interface
    interface peek_back
        module procedure :: deque_int32_peek_back
    end interface
    interface clear
        module procedure :: deque_int32_clear
    end interface
    interface size
        module procedure :: deque_int32_size
    end interface
    interface is_empty
        module procedure :: deque_int32_is_empty
    end interface
    interface capacity
        module procedure :: deque_int32_capacity
    end interface
    interface get_iterator
        module procedure :: deque_int32_get_iterator
    end interface
    interface deque_int32
        module procedure :: deque_int32_from_array
        module procedure :: deque_int32_from_iterable
    end interface
contains
    function deque_int32_from_array(values) result(this)

        integer(i4), intent(in) :: values(:)

        type(deque_int32) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_int32_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_int32) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_int32_push_front(this,value)
        class(deque_int32), intent(inout) :: this

        integer(i4), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_int32_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_int32_push_back(this,value)
        class(deque_int32), intent(inout) :: this

        integer(i4), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_int32_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_int32_pop_front(this) result(value)
        class(deque_int32), intent(inout) :: this

        integer(i4) :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_int32_pop_back(this) result(value)
        class(deque_int32), intent(inout) :: this

        integer(i4) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_int32_peek_front(this) result(value)
        class(deque_int32), intent(in) :: this

        integer(i4) :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_int32_peek_back(this) result(value)
        class(deque_int32), intent(in) :: this

        integer(i4) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

    end function
    subroutine deque_int32_clear(this)
        class(deque_int32), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_int32_size(this)
        class(deque_int32), intent(in) :: this
        deque_int32_size = this%used
    end function
    pure logical function deque_int32_is_empty(this)
        class(deque_int32), intent(in) :: this
        deque_int32_is_empty = this%used == 0
    end function
    pure integer function deque_int32_capacity(this)
        class(deque_int32), intent(in) :: this
        if (allocated(this%items)) then
            deque_int32_capacity = size(this%items)
        else
            deque_int32_capacity = 0
        end if
    end function
    subroutine deque_int32_grow(this)
        class(deque_int32), intent(inout) :: this

        integer(i4), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            this%items(i) = old(index)

        end do
        this%head = 1
    end subroutine
    function deque_int32_get_iterator(this) result(it)
        class(deque_int32), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_int32_iterator::it)
        select type(it)
        type is (deque_int32_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_int32_iterator_move_next(this)
        class(deque_int32_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_int32_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_int32_iterator_move_next = .true.
    end function
    subroutine deque_int32_iterator_reset(this)
        class(deque_int32_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_int32_iterator_assign(lhs,rhs)
        class(deque_int32_iterator), intent(out) :: lhs
        type(deque_int32_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_int32_iterator_finalize(this)
        type(deque_int32_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_int32_finalize(this)
        type(deque_int32), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_deque_int64
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_int64_iterator
    private
        class(deque_int64), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_int64_iterator_move_next
        procedure, pass(this), public :: reset     => deque_int64_iterator_reset
        procedure, pass(lhs), private :: assign => deque_int64_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_int64_iterator_finalize
    end type
    type, extends(iterable), public :: deque_int64
    private

        integer(i8), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_int64_push_front
        procedure, pass(this), public :: push_back   => deque_int64_push_back
        procedure, pass(this), public :: pop_front   => deque_int64_pop_front
        procedure, pass(this), public :: pop_back    => deque_int64_pop_back
        procedure, pass(this), public :: peek_front  => deque_int64_peek_front
        procedure, pass(this), public :: peek_back   => deque_int64_peek_back
        procedure, pass(this), public :: clear       => deque_int64_clear
        procedure, pass(this), public :: size        => deque_int64_size
        procedure, pass(this), public :: is_empty    => deque_int64_is_empty
        procedure, pass(this), public :: capacity    => deque_int64_capacity
        procedure, pass(this), public :: get_iterator => deque_int64_get_iterator
        final :: deque_int64_finalize
    end type
    interface push_front
        module procedure :: deque_int64_push_front
    end interface
    interface push_back
        module procedure :: deque_int64_push_back
    end interface
    interface pop_front
        module procedure :: deque_int64_pop_front
    end interface
    interface pop_back
        module procedure :: deque_int64_pop_back
    end interface
    interface peek_front
        module procedure :: deque_int64_peek_front
    end interface
    interface peek_back
        module procedure :: deque_int64_peek_back
    end interface
    interface clear
        module procedure :: deque_int64_clear
    end interface
    interface size
        module procedure :: deque_int64_size
    end interface
    interface is_empty
        module procedure :: deque_int64_is_empty
    end interface
    interface capacity
        module procedure :: deque_int64_capacity
    end interface
    interface get_iterator
        module procedure :: deque_int64_get_iterator
    end interface
    interface deque_int64
        module procedure :: deque_int64_from_array
        module procedure :: deque_int64_from_iterable
    end interface
contains
    function deque_int64_from_array(values) result(this)

        integer(i8), intent(in) :: values(:)

        type(deque_int64) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_int64_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_int64) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (integer(i8))
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_int64_push_front(this,value)
        class(deque_int64), intent(inout) :: this

        integer(i8), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_int64_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_int64_push_back(this,value)
        class(deque_int64), intent(inout) :: this

        integer(i8), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_int64_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_int64_pop_front(this) result(value)
        class(deque_int64), intent(inout) :: this

        integer(i8) :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_int64_pop_back(this) result(value)
        class(deque_int64), intent(inout) :: this

        integer(i8) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_int64_peek_front(this) result(value)
        class(deque_int64), intent(in) :: this

        integer(i8) :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_int64_peek_back(this) result(value)
        class(deque_int64), intent(in) :: this

        integer(i8) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

    end function
    subroutine deque_int64_clear(this)
        class(deque_int64), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_int64_size(this)
        class(deque_int64), intent(in) :: this
        deque_int64_size = this%used
    end function
    pure logical function deque_int64_is_empty(this)
        class(deque_int64), intent(in) :: this
        deque_int64_is_empty = this%used == 0
    end function
    pure integer function deque_int64_capacity(this)
        class(deque_int64), intent(in) :: this
        if (allocated(this%items)) then
            deque_int64_capacity = size(this%items)
        else
            deque_int64_capacity = 0
        end if
    end function
    subroutine deque_int64_grow(this)
        class(deque_int64), intent(inout) :: this

        integer(i8), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            this%items(i) = old(index)

        end do
        this%head = 1
    end subroutine
    function deque_int64_get_iterator(this) result(it)
        class(deque_int64), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_int64_iterator::it)
        select type(it)
        type is (deque_int64_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_int64_iterator_move_next(this)
        class(deque_int64_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_int64_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_int64_iterator_move_next = .true.
    end function
    subroutine deque_int64_iterator_reset(this)
        class(deque_int64_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_int64_iterator_assign(lhs,rhs)
        class(deque_int64_iterator), intent(out) :: lhs
        type(deque_int64_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_int64_iterator_finalize(this)
        type(deque_int64_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_int64_finalize(this)
        type(deque_int64), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_deque_real32
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_real32_iterator
    private
        class(deque_real32), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_real32_iterator_move_next
        procedure, pass(this), public :: reset     => deque_real32_iterator_reset
        procedure, pass(lhs), private :: assign => deque_real32_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_real32_iterator_finalize
    end type
    type, extends(iterable), public :: deque_real32
    private

        real(r4), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_real32_push_front
        procedure, pass(this), public :: push_back   => deque_real32_push_back
        procedure, pass(this), public :: pop_front   => deque_real32_pop_front
        procedure, pass(this), public :: pop_back    => deque_real32_pop_back
        procedure, pass(this), public :: peek_front  => deque_real32_peek_front
        procedure, pass(this), public :: peek_back   => deque_real32_peek_back
        procedure, pass(this), public :: clear       => deque_real32_clear
        procedure, pass(this), public :: size        => deque_real32_size
        procedure, pass(this), public :: is_empty    => deque_real32_is_empty
        procedure, pass(this), public :: capacity    => deque_real32_capacity
        procedure, pass(this), public :: get_iterator => deque_real32_get_iterator
        final :: deque_real32_finalize
    end type
    interface push_front
        module procedure :: deque_real32_push_front
    end interface
    interface push_back
        module procedure :: deque_real32_push_back
    end interface
    interface pop_front
        module procedure :: deque_real32_pop_front
    end interface
    interface pop_back
        module procedure :: deque_real32_pop_back
    end interface
    interface peek_front
        module procedure :: deque_real32_peek_front
    end interface
    interface peek_back
        module procedure :: deque_real32_peek_back
    end interface
    interface clear
        module procedure :: deque_real32_clear
    end interface
    interface size
        module procedure :: deque_real32_size
    end interface
    interface is_empty
        module procedure :: deque_real32_is_empty
    end interface
    interface capacity
        module procedure :: deque_real32_capacity
    end interface
    interface get_iterator
        module procedure :: deque_real32_get_iterator
    end interface
    interface deque_real32
        module procedure :: deque_real32_from_array
        module procedure :: deque_real32_from_iterable
    end interface
contains
    function deque_real32_from_array(values) result(this)

        real(r4), intent(in) :: values(:)

        type(deque_real32) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_real32_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_real32) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (real(r4))
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_real32_push_front(this,value)
        class(deque_real32), intent(inout) :: this

        real(r4), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_real32_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_real32_push_back(this,value)
        class(deque_real32), intent(inout) :: this

        real(r4), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_real32_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_real32_pop_front(this) result(value)
        class(deque_real32), intent(inout) :: this

        real(r4) :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_real32_pop_back(this) result(value)
        class(deque_real32), intent(inout) :: this

        real(r4) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_real32_peek_front(this) result(value)
        class(deque_real32), intent(in) :: this

        real(r4) :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_real32_peek_back(this) result(value)
        class(deque_real32), intent(in) :: this

        real(r4) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

    end function
    subroutine deque_real32_clear(this)
        class(deque_real32), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_real32_size(this)
        class(deque_real32), intent(in) :: this
        deque_real32_size = this%used
    end function
    pure logical function deque_real32_is_empty(this)
        class(deque_real32), intent(in) :: this
        deque_real32_is_empty = this%used == 0
    end function
    pure integer function deque_real32_capacity(this)
        class(deque_real32), intent(in) :: this
        if (allocated(this%items)) then
            deque_real32_capacity = size(this%items)
        else
            deque_real32_capacity = 0
        end if
    end function
    subroutine deque_real32_grow(this)
        class(deque_real32), intent(inout) :: this

        real(r4), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            this%items(i) = old(index)

        end do
        this%head = 1
    end subroutine
    function deque_real32_get_iterator(this) result(it)
        class(deque_real32), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_real32_iterator::it)
        select type(it)
        type is (deque_real32_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_real32_iterator_move_next(this)
        class(deque_real32_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_real32_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_real32_iterator_move_next = .true.
    end function
    subroutine deque_real32_iterator_reset(this)
        class(deque_real32_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_real32_iterator_assign(lhs,rhs)
        class(deque_real32_iterator), intent(out) :: lhs
        type(deque_real32_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_real32_iterator_finalize(this)
        type(deque_real32_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_real32_finalize(this)
        type(deque_real32), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_deque_real64
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_real64_iterator
    private
        class(deque_real64), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_real64_iterator_move_next
        procedure, pass(this), public :: reset     => deque_real64_iterator_reset
        procedure, pass(lhs), private :: assign => deque_real64_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_real64_iterator_finalize
    end type
    type, extends(iterable), public :: deque_real64
    private

        real(r8), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_real64_push_front
        procedure, pass(this), public :: push_back   => deque_real64_push_back
        procedure, pass(this), public :: pop_front   => deque_real64_pop_front
        procedure, pass(this), public :: pop_back    => deque_real64_pop_back
        procedure, pass(this), public :: peek_front  => deque_real64_peek_front
        procedure, pass(this), public :: peek_back   => deque_real64_peek_back
        procedure, pass(this), public :: clear       => deque_real64_clear
        procedure, pass(this), public :: size        => deque_real64_size
        procedure, pass(this), public :: is_empty    => deque_real64_is_empty
        procedure, pass(this), public :: capacity    => deque_real64_capacity
        procedure, pass(this), public :: get_iterator => deque_real64_get_iterator
        final :: deque_real64_finalize
    end type
    interface push_front
        module procedure :: deque_real64_push_front
    end interface
    interface push_back
        module procedure :: deque_real64_push_back
    end interface
    interface pop_front
        module procedure :: deque_real64_pop_front
    end interface
    interface pop_back
        module procedure :: deque_real64_pop_back
    end interface
    interface peek_front
        module procedure :: deque_real64_peek_front
    end interface
    interface peek_back
        module procedure :: deque_real64_peek_back
    end interface
    interface clear
        module procedure :: deque_real64_clear
    end interface
    interface size
        module procedure :: deque_real64_size
    end interface
    interface is_empty
        module procedure :: deque_real64_is_empty
    end interface
    interface capacity
        module procedure :: deque_real64_capacity
    end interface
    interface get_iterator
        module procedure :: deque_real64_get_iterator
    end interface
    interface deque_real64
        module procedure :: deque_real64_from_array
        module procedure :: deque_real64_from_iterable
    end interface
contains
    function deque_real64_from_array(values) result(this)

        real(r8), intent(in) :: values(:)

        type(deque_real64) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_real64_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_real64) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (real(r8))
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_real64_push_front(this,value)
        class(deque_real64), intent(inout) :: this

        real(r8), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_real64_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_real64_push_back(this,value)
        class(deque_real64), intent(inout) :: this

        real(r8), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_real64_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_real64_pop_front(this) result(value)
        class(deque_real64), intent(inout) :: this

        real(r8) :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_real64_pop_back(this) result(value)
        class(deque_real64), intent(inout) :: this

        real(r8) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_real64_peek_front(this) result(value)
        class(deque_real64), intent(in) :: this

        real(r8) :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_real64_peek_back(this) result(value)
        class(deque_real64), intent(in) :: this

        real(r8) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

    end function
    subroutine deque_real64_clear(this)
        class(deque_real64), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_real64_size(this)
        class(deque_real64), intent(in) :: this
        deque_real64_size = this%used
    end function
    pure logical function deque_real64_is_empty(this)
        class(deque_real64), intent(in) :: this
        deque_real64_is_empty = this%used == 0
    end function
    pure integer function deque_real64_capacity(this)
        class(deque_real64), intent(in) :: this
        if (allocated(this%items)) then
            deque_real64_capacity = size(this%items)
        else
            deque_real64_capacity = 0
        end if
    end function
    subroutine deque_real64_grow(this)
        class(deque_real64), intent(inout) :: this

        real(r8), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            this%items(i) = old(index)

        end do
        this%head = 1
    end subroutine
    function deque_real64_get_iterator(this) result(it)
        class(deque_real64), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_real64_iterator::it)
        select type(it)
        type is (deque_real64_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_real64_iterator_move_next(this)
        class(deque_real64_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_real64_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_real64_iterator_move_next = .true.
    end function
    subroutine deque_real64_iterator_reset(this)
        class(deque_real64_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_real64_iterator_assign(lhs,rhs)
        class(deque_real64_iterator), intent(out) :: lhs
        type(deque_real64_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_real64_iterator_finalize(this)
        type(deque_real64_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_real64_finalize(this)
        type(deque_real64), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

#ifdef _R16

module collections_deque_real128
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_real128_iterator
    private
        class(deque_real128), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_real128_iterator_move_next
        procedure, pass(this), public :: reset     => deque_real128_iterator_reset
        procedure, pass(lhs), private :: assign => deque_real128_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_real128_iterator_finalize
    end type
    type, extends(iterable), public :: deque_real128
    private

        real(r16), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_real128_push_front
        procedure, pass(this), public :: push_back   => deque_real128_push_back
        procedure, pass(this), public :: pop_front   => deque_real128_pop_front
        procedure, pass(this), public :: pop_back    => deque_real128_pop_back
        procedure, pass(this), public :: peek_front  => deque_real128_peek_front
        procedure, pass(this), public :: peek_back   => deque_real128_peek_back
        procedure, pass(this), public :: clear       => deque_real128_clear
        procedure, pass(this), public :: size        => deque_real128_size
        procedure, pass(this), public :: is_empty    => deque_real128_is_empty
        procedure, pass(this), public :: capacity    => deque_real128_capacity
        procedure, pass(this), public :: get_iterator => deque_real128_get_iterator
        final :: deque_real128_finalize
    end type
    interface push_front
        module procedure :: deque_real128_push_front
    end interface
    interface push_back
        module procedure :: deque_real128_push_back
    end interface
    interface pop_front
        module procedure :: deque_real128_pop_front
    end interface
    interface pop_back
        module procedure :: deque_real128_pop_back
    end interface
    interface peek_front
        module procedure :: deque_real128_peek_front
    end interface
    interface peek_back
        module procedure :: deque_real128_peek_back
    end interface
    interface clear
        module procedure :: deque_real128_clear
    end interface
    interface size
        module procedure :: deque_real128_size
    end interface
    interface is_empty
        module procedure :: deque_real128_is_empty
    end interface
    interface capacity
        module procedure :: deque_real128_capacity
    end interface
    interface get_iterator
        module procedure :: deque_real128_get_iterator
    end interface
    interface deque_real128
        module procedure :: deque_real128_from_array
        module procedure :: deque_real128_from_iterable
    end interface
contains
    function deque_real128_from_array(values) result(this)

        real(r16), intent(in) :: values(:)

        type(deque_real128) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_real128_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_real128) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (real(r16))
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_real128_push_front(this,value)
        class(deque_real128), intent(inout) :: this

        real(r16), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_real128_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_real128_push_back(this,value)
        class(deque_real128), intent(inout) :: this

        real(r16), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_real128_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_real128_pop_front(this) result(value)
        class(deque_real128), intent(inout) :: this

        real(r16) :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_real128_pop_back(this) result(value)
        class(deque_real128), intent(inout) :: this

        real(r16) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_real128_peek_front(this) result(value)
        class(deque_real128), intent(in) :: this

        real(r16) :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_real128_peek_back(this) result(value)
        class(deque_real128), intent(in) :: this

        real(r16) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

    end function
    subroutine deque_real128_clear(this)
        class(deque_real128), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_real128_size(this)
        class(deque_real128), intent(in) :: this
        deque_real128_size = this%used
    end function
    pure logical function deque_real128_is_empty(this)
        class(deque_real128), intent(in) :: this
        deque_real128_is_empty = this%used == 0
    end function
    pure integer function deque_real128_capacity(this)
        class(deque_real128), intent(in) :: this
        if (allocated(this%items)) then
            deque_real128_capacity = size(this%items)
        else
            deque_real128_capacity = 0
        end if
    end function
    subroutine deque_real128_grow(this)
        class(deque_real128), intent(inout) :: this

        real(r16), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            this%items(i) = old(index)

        end do
        this%head = 1
    end subroutine
    function deque_real128_get_iterator(this) result(it)
        class(deque_real128), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_real128_iterator::it)
        select type(it)
        type is (deque_real128_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_real128_iterator_move_next(this)
        class(deque_real128_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_real128_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_real128_iterator_move_next = .true.
    end function
    subroutine deque_real128_iterator_reset(this)
        class(deque_real128_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_real128_iterator_assign(lhs,rhs)
        class(deque_real128_iterator), intent(out) :: lhs
        type(deque_real128_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_real128_iterator_finalize(this)
        type(deque_real128_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_real128_finalize(this)
        type(deque_real128), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

#endif

module collections_deque_complex32
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_complex32_iterator
    private
        class(deque_complex32), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_complex32_iterator_move_next
        procedure, pass(this), public :: reset     => deque_complex32_iterator_reset
        procedure, pass(lhs), private :: assign => deque_complex32_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_complex32_iterator_finalize
    end type
    type, extends(iterable), public :: deque_complex32
    private

        complex(r4), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_complex32_push_front
        procedure, pass(this), public :: push_back   => deque_complex32_push_back
        procedure, pass(this), public :: pop_front   => deque_complex32_pop_front
        procedure, pass(this), public :: pop_back    => deque_complex32_pop_back
        procedure, pass(this), public :: peek_front  => deque_complex32_peek_front
        procedure, pass(this), public :: peek_back   => deque_complex32_peek_back
        procedure, pass(this), public :: clear       => deque_complex32_clear
        procedure, pass(this), public :: size        => deque_complex32_size
        procedure, pass(this), public :: is_empty    => deque_complex32_is_empty
        procedure, pass(this), public :: capacity    => deque_complex32_capacity
        procedure, pass(this), public :: get_iterator => deque_complex32_get_iterator
        final :: deque_complex32_finalize
    end type
    interface push_front
        module procedure :: deque_complex32_push_front
    end interface
    interface push_back
        module procedure :: deque_complex32_push_back
    end interface
    interface pop_front
        module procedure :: deque_complex32_pop_front
    end interface
    interface pop_back
        module procedure :: deque_complex32_pop_back
    end interface
    interface peek_front
        module procedure :: deque_complex32_peek_front
    end interface
    interface peek_back
        module procedure :: deque_complex32_peek_back
    end interface
    interface clear
        module procedure :: deque_complex32_clear
    end interface
    interface size
        module procedure :: deque_complex32_size
    end interface
    interface is_empty
        module procedure :: deque_complex32_is_empty
    end interface
    interface capacity
        module procedure :: deque_complex32_capacity
    end interface
    interface get_iterator
        module procedure :: deque_complex32_get_iterator
    end interface
    interface deque_complex32
        module procedure :: deque_complex32_from_array
        module procedure :: deque_complex32_from_iterable
    end interface
contains
    function deque_complex32_from_array(values) result(this)

        complex(r4), intent(in) :: values(:)

        type(deque_complex32) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_complex32_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_complex32) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (complex(r4))
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_complex32_push_front(this,value)
        class(deque_complex32), intent(inout) :: this

        complex(r4), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_complex32_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_complex32_push_back(this,value)
        class(deque_complex32), intent(inout) :: this

        complex(r4), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_complex32_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_complex32_pop_front(this) result(value)
        class(deque_complex32), intent(inout) :: this

        complex(r4) :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_complex32_pop_back(this) result(value)
        class(deque_complex32), intent(inout) :: this

        complex(r4) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_complex32_peek_front(this) result(value)
        class(deque_complex32), intent(in) :: this

        complex(r4) :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_complex32_peek_back(this) result(value)
        class(deque_complex32), intent(in) :: this

        complex(r4) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

    end function
    subroutine deque_complex32_clear(this)
        class(deque_complex32), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_complex32_size(this)
        class(deque_complex32), intent(in) :: this
        deque_complex32_size = this%used
    end function
    pure logical function deque_complex32_is_empty(this)
        class(deque_complex32), intent(in) :: this
        deque_complex32_is_empty = this%used == 0
    end function
    pure integer function deque_complex32_capacity(this)
        class(deque_complex32), intent(in) :: this
        if (allocated(this%items)) then
            deque_complex32_capacity = size(this%items)
        else
            deque_complex32_capacity = 0
        end if
    end function
    subroutine deque_complex32_grow(this)
        class(deque_complex32), intent(inout) :: this

        complex(r4), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            this%items(i) = old(index)

        end do
        this%head = 1
    end subroutine
    function deque_complex32_get_iterator(this) result(it)
        class(deque_complex32), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_complex32_iterator::it)
        select type(it)
        type is (deque_complex32_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_complex32_iterator_move_next(this)
        class(deque_complex32_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_complex32_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_complex32_iterator_move_next = .true.
    end function
    subroutine deque_complex32_iterator_reset(this)
        class(deque_complex32_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_complex32_iterator_assign(lhs,rhs)
        class(deque_complex32_iterator), intent(out) :: lhs
        type(deque_complex32_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_complex32_iterator_finalize(this)
        type(deque_complex32_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_complex32_finalize(this)
        type(deque_complex32), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_deque_complex64
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_complex64_iterator
    private
        class(deque_complex64), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_complex64_iterator_move_next
        procedure, pass(this), public :: reset     => deque_complex64_iterator_reset
        procedure, pass(lhs), private :: assign => deque_complex64_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_complex64_iterator_finalize
    end type
    type, extends(iterable), public :: deque_complex64
    private

        complex(r8), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_complex64_push_front
        procedure, pass(this), public :: push_back   => deque_complex64_push_back
        procedure, pass(this), public :: pop_front   => deque_complex64_pop_front
        procedure, pass(this), public :: pop_back    => deque_complex64_pop_back
        procedure, pass(this), public :: peek_front  => deque_complex64_peek_front
        procedure, pass(this), public :: peek_back   => deque_complex64_peek_back
        procedure, pass(this), public :: clear       => deque_complex64_clear
        procedure, pass(this), public :: size        => deque_complex64_size
        procedure, pass(this), public :: is_empty    => deque_complex64_is_empty
        procedure, pass(this), public :: capacity    => deque_complex64_capacity
        procedure, pass(this), public :: get_iterator => deque_complex64_get_iterator
        final :: deque_complex64_finalize
    end type
    interface push_front
        module procedure :: deque_complex64_push_front
    end interface
    interface push_back
        module procedure :: deque_complex64_push_back
    end interface
    interface pop_front
        module procedure :: deque_complex64_pop_front
    end interface
    interface pop_back
        module procedure :: deque_complex64_pop_back
    end interface
    interface peek_front
        module procedure :: deque_complex64_peek_front
    end interface
    interface peek_back
        module procedure :: deque_complex64_peek_back
    end interface
    interface clear
        module procedure :: deque_complex64_clear
    end interface
    interface size
        module procedure :: deque_complex64_size
    end interface
    interface is_empty
        module procedure :: deque_complex64_is_empty
    end interface
    interface capacity
        module procedure :: deque_complex64_capacity
    end interface
    interface get_iterator
        module procedure :: deque_complex64_get_iterator
    end interface
    interface deque_complex64
        module procedure :: deque_complex64_from_array
        module procedure :: deque_complex64_from_iterable
    end interface
contains
    function deque_complex64_from_array(values) result(this)

        complex(r8), intent(in) :: values(:)

        type(deque_complex64) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_complex64_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_complex64) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (complex(r8))
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_complex64_push_front(this,value)
        class(deque_complex64), intent(inout) :: this

        complex(r8), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_complex64_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_complex64_push_back(this,value)
        class(deque_complex64), intent(inout) :: this

        complex(r8), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_complex64_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_complex64_pop_front(this) result(value)
        class(deque_complex64), intent(inout) :: this

        complex(r8) :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_complex64_pop_back(this) result(value)
        class(deque_complex64), intent(inout) :: this

        complex(r8) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_complex64_peek_front(this) result(value)
        class(deque_complex64), intent(in) :: this

        complex(r8) :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_complex64_peek_back(this) result(value)
        class(deque_complex64), intent(in) :: this

        complex(r8) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

    end function
    subroutine deque_complex64_clear(this)
        class(deque_complex64), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_complex64_size(this)
        class(deque_complex64), intent(in) :: this
        deque_complex64_size = this%used
    end function
    pure logical function deque_complex64_is_empty(this)
        class(deque_complex64), intent(in) :: this
        deque_complex64_is_empty = this%used == 0
    end function
    pure integer function deque_complex64_capacity(this)
        class(deque_complex64), intent(in) :: this
        if (allocated(this%items)) then
            deque_complex64_capacity = size(this%items)
        else
            deque_complex64_capacity = 0
        end if
    end function
    subroutine deque_complex64_grow(this)
        class(deque_complex64), intent(inout) :: this

        complex(r8), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            this%items(i) = old(index)

        end do
        this%head = 1
    end subroutine
    function deque_complex64_get_iterator(this) result(it)
        class(deque_complex64), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_complex64_iterator::it)
        select type(it)
        type is (deque_complex64_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_complex64_iterator_move_next(this)
        class(deque_complex64_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_complex64_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_complex64_iterator_move_next = .true.
    end function
    subroutine deque_complex64_iterator_reset(this)
        class(deque_complex64_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_complex64_iterator_assign(lhs,rhs)
        class(deque_complex64_iterator), intent(out) :: lhs
        type(deque_complex64_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_complex64_iterator_finalize(this)
        type(deque_complex64_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_complex64_finalize(this)
        type(deque_complex64), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

#ifdef _R16

module collections_deque_complex128
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_complex128_iterator
    private
        class(deque_complex128), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_complex128_iterator_move_next
        procedure, pass(this), public :: reset     => deque_complex128_iterator_reset
        procedure, pass(lhs), private :: assign => deque_complex128_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_complex128_iterator_finalize
    end type
    type, extends(iterable), public :: deque_complex128
    private

        complex(r16), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_complex128_push_front
        procedure, pass(this), public :: push_back   => deque_complex128_push_back
        procedure, pass(this), public :: pop_front   => deque_complex128_pop_front
        procedure, pass(this), public :: pop_back    => deque_complex128_pop_back
        procedure, pass(this), public :: peek_front  => deque_complex128_peek_front
        procedure, pass(this), public :: peek_back   => deque_complex128_peek_back
        procedure, pass(this), public :: clear       => deque_complex128_clear
        procedure, pass(this), public :: size        => deque_complex128_size
        procedure, pass(this), public :: is_empty    => deque_complex128_is_empty
        procedure, pass(this), public :: capacity    => deque_complex128_capacity
        procedure, pass(this), public :: get_iterator => deque_complex128_get_iterator
        final :: deque_complex128_finalize
    end type
    interface push_front
        module procedure :: deque_complex128_push_front
    end interface
    interface push_back
        module procedure :: deque_complex128_push_back
    end interface
    interface pop_front
        module procedure :: deque_complex128_pop_front
    end interface
    interface pop_back
        module procedure :: deque_complex128_pop_back
    end interface
    interface peek_front
        module procedure :: deque_complex128_peek_front
    end interface
    interface peek_back
        module procedure :: deque_complex128_peek_back
    end interface
    interface clear
        module procedure :: deque_complex128_clear
    end interface
    interface size
        module procedure :: deque_complex128_size
    end interface
    interface is_empty
        module procedure :: deque_complex128_is_empty
    end interface
    interface capacity
        module procedure :: deque_complex128_capacity
    end interface
    interface get_iterator
        module procedure :: deque_complex128_get_iterator
    end interface
    interface deque_complex128
        module procedure :: deque_complex128_from_array
        module procedure :: deque_complex128_from_iterable
    end interface
contains
    function deque_complex128_from_array(values) result(this)

        complex(r16), intent(in) :: values(:)

        type(deque_complex128) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_complex128_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_complex128) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (complex(r16))
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_complex128_push_front(this,value)
        class(deque_complex128), intent(inout) :: this

        complex(r16), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_complex128_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_complex128_push_back(this,value)
        class(deque_complex128), intent(inout) :: this

        complex(r16), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_complex128_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_complex128_pop_front(this) result(value)
        class(deque_complex128), intent(inout) :: this

        complex(r16) :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_complex128_pop_back(this) result(value)
        class(deque_complex128), intent(inout) :: this

        complex(r16) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_complex128_peek_front(this) result(value)
        class(deque_complex128), intent(in) :: this

        complex(r16) :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_complex128_peek_back(this) result(value)
        class(deque_complex128), intent(in) :: this

        complex(r16) :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

    end function
    subroutine deque_complex128_clear(this)
        class(deque_complex128), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_complex128_size(this)
        class(deque_complex128), intent(in) :: this
        deque_complex128_size = this%used
    end function
    pure logical function deque_complex128_is_empty(this)
        class(deque_complex128), intent(in) :: this
        deque_complex128_is_empty = this%used == 0
    end function
    pure integer function deque_complex128_capacity(this)
        class(deque_complex128), intent(in) :: this
        if (allocated(this%items)) then
            deque_complex128_capacity = size(this%items)
        else
            deque_complex128_capacity = 0
        end if
    end function
    subroutine deque_complex128_grow(this)
        class(deque_complex128), intent(inout) :: this

        complex(r16), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            this%items(i) = old(index)

        end do
        this%head = 1
    end subroutine
    function deque_complex128_get_iterator(this) result(it)
        class(deque_complex128), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_complex128_iterator::it)
        select type(it)
        type is (deque_complex128_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_complex128_iterator_move_next(this)
        class(deque_complex128_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_complex128_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_complex128_iterator_move_next = .true.
    end function
    subroutine deque_complex128_iterator_reset(this)
        class(deque_complex128_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_complex128_iterator_assign(lhs,rhs)
        class(deque_complex128_iterator), intent(out) :: lhs
        type(deque_complex128_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_complex128_iterator_finalize(this)
        type(deque_complex128_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_complex128_finalize(this)
        type(deque_complex128), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

#endif

module collections_deque_logical
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_logical_iterator
    private
        class(deque_logical), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_logical_iterator_move_next
        procedure, pass(this), public :: reset     => deque_logical_iterator_reset
        procedure, pass(lhs), private :: assign => deque_logical_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_logical_iterator_finalize
    end type
    type, extends(iterable), public :: deque_logical
    private

        logical, allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_logical_push_front
        procedure, pass(this), public :: push_back   => deque_logical_push_back
        procedure, pass(this), public :: pop_front   => deque_logical_pop_front
        procedure, pass(this), public :: pop_back    => deque_logical_pop_back
        procedure, pass(this), public :: peek_front  => deque_logical_peek_front
        procedure, pass(this), public :: peek_back   => deque_logical_peek_back
        procedure, pass(this), public :: clear       => deque_logical_clear
        procedure, pass(this), public :: size        => deque_logical_size
        procedure, pass(this), public :: is_empty    => deque_logical_is_empty
        procedure, pass(this), public :: capacity    => deque_logical_capacity
        procedure, pass(this), public :: get_iterator => deque_logical_get_iterator
        final :: deque_logical_finalize
    end type
    interface push_front
        module procedure :: deque_logical_push_front
    end interface
    interface push_back
        module procedure :: deque_logical_push_back
    end interface
    interface pop_front
        module procedure :: deque_logical_pop_front
    end interface
    interface pop_back
        module procedure :: deque_logical_pop_back
    end interface
    interface peek_front
        module procedure :: deque_logical_peek_front
    end interface
    interface peek_back
        module procedure :: deque_logical_peek_back
    end interface
    interface clear
        module procedure :: deque_logical_clear
    end interface
    interface size
        module procedure :: deque_logical_size
    end interface
    interface is_empty
        module procedure :: deque_logical_is_empty
    end interface
    interface capacity
        module procedure :: deque_logical_capacity
    end interface
    interface get_iterator
        module procedure :: deque_logical_get_iterator
    end interface
    interface deque_logical
        module procedure :: deque_logical_from_array
        module procedure :: deque_logical_from_iterable
    end interface
contains
    function deque_logical_from_array(values) result(this)

        logical, intent(in) :: values(:)

        type(deque_logical) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_logical_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_logical) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (logical)
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_logical_push_front(this,value)
        class(deque_logical), intent(inout) :: this

        logical, intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_logical_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_logical_push_back(this,value)
        class(deque_logical), intent(inout) :: this

        logical, intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_logical_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_logical_pop_front(this) result(value)
        class(deque_logical), intent(inout) :: this

        logical :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_logical_pop_back(this) result(value)
        class(deque_logical), intent(inout) :: this

        logical :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_logical_peek_front(this) result(value)
        class(deque_logical), intent(in) :: this

        logical :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_logical_peek_back(this) result(value)
        class(deque_logical), intent(in) :: this

        logical :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        value = this%items(index)

    end function
    subroutine deque_logical_clear(this)
        class(deque_logical), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_logical_size(this)
        class(deque_logical), intent(in) :: this
        deque_logical_size = this%used
    end function
    pure logical function deque_logical_is_empty(this)
        class(deque_logical), intent(in) :: this
        deque_logical_is_empty = this%used == 0
    end function
    pure integer function deque_logical_capacity(this)
        class(deque_logical), intent(in) :: this
        if (allocated(this%items)) then
            deque_logical_capacity = size(this%items)
        else
            deque_logical_capacity = 0
        end if
    end function
    subroutine deque_logical_grow(this)
        class(deque_logical), intent(inout) :: this

        logical, allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            this%items(i) = old(index)

        end do
        this%head = 1
    end subroutine
    function deque_logical_get_iterator(this) result(it)
        class(deque_logical), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_logical_iterator::it)
        select type(it)
        type is (deque_logical_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_logical_iterator_move_next(this)
        class(deque_logical_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_logical_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_logical_iterator_move_next = .true.
    end function
    subroutine deque_logical_iterator_reset(this)
        class(deque_logical_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_logical_iterator_assign(lhs,rhs)
        class(deque_logical_iterator), intent(out) :: lhs
        type(deque_logical_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_logical_iterator_finalize(this)
        type(deque_logical_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_logical_finalize(this)
        type(deque_logical), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_deque_string
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, private :: deque_string_item
        character(:), allocatable :: value
    end type

    type, extends(iterator), public :: deque_string_iterator
    private
        class(deque_string), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_string_iterator_move_next
        procedure, pass(this), public :: reset     => deque_string_iterator_reset
        procedure, pass(lhs), private :: assign => deque_string_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_string_iterator_finalize
    end type
    type, extends(iterable), public :: deque_string
    private

        type(deque_string_item), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_string_push_front
        procedure, pass(this), public :: push_back   => deque_string_push_back
        procedure, pass(this), public :: pop_front   => deque_string_pop_front
        procedure, pass(this), public :: pop_back    => deque_string_pop_back
        procedure, pass(this), public :: peek_front  => deque_string_peek_front
        procedure, pass(this), public :: peek_back   => deque_string_peek_back
        procedure, pass(this), public :: clear       => deque_string_clear
        procedure, pass(this), public :: size        => deque_string_size
        procedure, pass(this), public :: is_empty    => deque_string_is_empty
        procedure, pass(this), public :: capacity    => deque_string_capacity
        procedure, pass(this), public :: get_iterator => deque_string_get_iterator
        final :: deque_string_finalize
    end type
    interface push_front
        module procedure :: deque_string_push_front
    end interface
    interface push_back
        module procedure :: deque_string_push_back
    end interface
    interface pop_front
        module procedure :: deque_string_pop_front
    end interface
    interface pop_back
        module procedure :: deque_string_pop_back
    end interface
    interface peek_front
        module procedure :: deque_string_peek_front
    end interface
    interface peek_back
        module procedure :: deque_string_peek_back
    end interface
    interface clear
        module procedure :: deque_string_clear
    end interface
    interface size
        module procedure :: deque_string_size
    end interface
    interface is_empty
        module procedure :: deque_string_is_empty
    end interface
    interface capacity
        module procedure :: deque_string_capacity
    end interface
    interface get_iterator
        module procedure :: deque_string_get_iterator
    end interface
    interface deque_string
        module procedure :: deque_string_from_array
        module procedure :: deque_string_from_iterable
    end interface
contains
    function deque_string_from_array(values) result(this)

        character(*), intent(in) :: values(:)

        type(deque_string) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_string_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_string) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (character(*))
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_string_push_front(this,value)
        class(deque_string), intent(inout) :: this

        character(*), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_string_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        allocate(this%items(this%head)%value,source=value)

        this%used = this%used + 1
    end subroutine
    subroutine deque_string_push_back(this,value)
        class(deque_string), intent(inout) :: this

        character(*), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_string_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        allocate(this%items(index)%value,source=value)

        this%used = this%used + 1
    end subroutine
    function deque_string_pop_front(this) result(value)
        class(deque_string), intent(inout) :: this

        character(:), allocatable :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        call move_alloc(this%items(this%head)%value, value)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_string_pop_back(this) result(value)
        class(deque_string), intent(inout) :: this

        character(:), allocatable :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        call move_alloc(this%items(index)%value, value)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_string_peek_front(this) result(value)
        class(deque_string), intent(in) :: this

        character(:), allocatable :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
        associate (item => this%items(this%head)%value)
            allocate(value, source=item)
        end associate

    end function
    function deque_string_peek_back(this) result(value)
        class(deque_string), intent(in) :: this

        character(:), allocatable :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
        associate (item => this%items(index)%value)
            allocate(value, source=item)
        end associate

    end function
    subroutine deque_string_clear(this)
        class(deque_string), intent(inout) :: this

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

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_string_size(this)
        class(deque_string), intent(in) :: this
        deque_string_size = this%used
    end function
    pure logical function deque_string_is_empty(this)
        class(deque_string), intent(in) :: this
        deque_string_is_empty = this%used == 0
    end function
    pure integer function deque_string_capacity(this)
        class(deque_string), intent(in) :: this
        if (allocated(this%items)) then
            deque_string_capacity = size(this%items)
        else
            deque_string_capacity = 0
        end if
    end function
    subroutine deque_string_grow(this)
        class(deque_string), intent(inout) :: this

        type(deque_string_item), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            call move_alloc(old(index)%value,this%items(i)%value)

        end do
        this%head = 1
    end subroutine
    function deque_string_get_iterator(this) result(it)
        class(deque_string), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_string_iterator::it)
        select type(it)
        type is (deque_string_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_string_iterator_move_next(this)
        class(deque_string_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_string_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)%value

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_string_iterator_move_next = .true.
    end function
    subroutine deque_string_iterator_reset(this)
        class(deque_string_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_string_iterator_assign(lhs,rhs)
        class(deque_string_iterator), intent(out) :: lhs
        type(deque_string_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_string_iterator_finalize(this)
        type(deque_string_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_string_finalize(this)
        type(deque_string), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_deque_equatable
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, private :: deque_equatable_item
        class(equatable), allocatable :: value
    end type

    type, extends(iterator), public :: deque_equatable_iterator
    private
        class(deque_equatable), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_equatable_iterator_move_next
        procedure, pass(this), public :: reset     => deque_equatable_iterator_reset
        procedure, pass(lhs), private :: assign => deque_equatable_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_equatable_iterator_finalize
    end type
    type, extends(iterable), public :: deque_equatable
    private

        type(deque_equatable_item), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_equatable_push_front
        procedure, pass(this), public :: push_back   => deque_equatable_push_back
        procedure, pass(this), public :: pop_front   => deque_equatable_pop_front
        procedure, pass(this), public :: pop_back    => deque_equatable_pop_back
        procedure, pass(this), public :: peek_front  => deque_equatable_peek_front
        procedure, pass(this), public :: peek_back   => deque_equatable_peek_back
        procedure, pass(this), public :: clear       => deque_equatable_clear
        procedure, pass(this), public :: size        => deque_equatable_size
        procedure, pass(this), public :: is_empty    => deque_equatable_is_empty
        procedure, pass(this), public :: capacity    => deque_equatable_capacity
        procedure, pass(this), public :: get_iterator => deque_equatable_get_iterator
        final :: deque_equatable_finalize
    end type
    interface push_front
        module procedure :: deque_equatable_push_front
    end interface
    interface push_back
        module procedure :: deque_equatable_push_back
    end interface
    interface pop_front
        module procedure :: deque_equatable_pop_front
    end interface
    interface pop_back
        module procedure :: deque_equatable_pop_back
    end interface
    interface peek_front
        module procedure :: deque_equatable_peek_front
    end interface
    interface peek_back
        module procedure :: deque_equatable_peek_back
    end interface
    interface clear
        module procedure :: deque_equatable_clear
    end interface
    interface size
        module procedure :: deque_equatable_size
    end interface
    interface is_empty
        module procedure :: deque_equatable_is_empty
    end interface
    interface capacity
        module procedure :: deque_equatable_capacity
    end interface
    interface get_iterator
        module procedure :: deque_equatable_get_iterator
    end interface
    interface deque_equatable
        module procedure :: deque_equatable_from_array
        module procedure :: deque_equatable_from_iterable
    end interface
contains
    function deque_equatable_from_array(values) result(this)

        class(equatable), intent(in) :: values(:)

        type(deque_equatable) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_equatable_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_equatable) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            class is (equatable)
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_equatable_push_front(this,value)
        class(deque_equatable), intent(inout) :: this

        class(equatable), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_equatable_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        allocate(this%items(this%head)%value,source=value)

        this%used = this%used + 1
    end subroutine
    subroutine deque_equatable_push_back(this,value)
        class(deque_equatable), intent(inout) :: this

        class(equatable), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_equatable_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        allocate(this%items(index)%value,source=value)

        this%used = this%used + 1
    end subroutine
    function deque_equatable_pop_front(this) result(value)
        class(deque_equatable), intent(inout) :: this

        class(equatable), allocatable :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        call move_alloc(this%items(this%head)%value, value)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_equatable_pop_back(this) result(value)
        class(deque_equatable), intent(inout) :: this

        class(equatable), allocatable :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        call move_alloc(this%items(index)%value, value)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_equatable_peek_front(this) result(value)
        class(deque_equatable), intent(in) :: this

        class(equatable), allocatable :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
        associate (item => this%items(this%head)%value)
            allocate(value, source=item)
        end associate

    end function
    function deque_equatable_peek_back(this) result(value)
        class(deque_equatable), intent(in) :: this

        class(equatable), allocatable :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
        associate (item => this%items(index)%value)
            allocate(value, source=item)
        end associate

    end function
    subroutine deque_equatable_clear(this)
        class(deque_equatable), intent(inout) :: this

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

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_equatable_size(this)
        class(deque_equatable), intent(in) :: this
        deque_equatable_size = this%used
    end function
    pure logical function deque_equatable_is_empty(this)
        class(deque_equatable), intent(in) :: this
        deque_equatable_is_empty = this%used == 0
    end function
    pure integer function deque_equatable_capacity(this)
        class(deque_equatable), intent(in) :: this
        if (allocated(this%items)) then
            deque_equatable_capacity = size(this%items)
        else
            deque_equatable_capacity = 0
        end if
    end function
    subroutine deque_equatable_grow(this)
        class(deque_equatable), intent(inout) :: this

        type(deque_equatable_item), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            call move_alloc(old(index)%value,this%items(i)%value)

        end do
        this%head = 1
    end subroutine
    function deque_equatable_get_iterator(this) result(it)
        class(deque_equatable), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_equatable_iterator::it)
        select type(it)
        type is (deque_equatable_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_equatable_iterator_move_next(this)
        class(deque_equatable_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_equatable_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)%value

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_equatable_iterator_move_next = .true.
    end function
    subroutine deque_equatable_iterator_reset(this)
        class(deque_equatable_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_equatable_iterator_assign(lhs,rhs)
        class(deque_equatable_iterator), intent(out) :: lhs
        type(deque_equatable_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_equatable_iterator_finalize(this)
        type(deque_equatable_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_equatable_finalize(this)
        type(deque_equatable), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_deque_object
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, private :: deque_object_item
        class(object), allocatable :: value
    end type

    type, extends(iterator), public :: deque_object_iterator
    private
        class(deque_object), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_object_iterator_move_next
        procedure, pass(this), public :: reset     => deque_object_iterator_reset
        procedure, pass(lhs), private :: assign => deque_object_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_object_iterator_finalize
    end type
    type, extends(iterable), public :: deque_object
    private

        type(deque_object_item), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_object_push_front
        procedure, pass(this), public :: push_back   => deque_object_push_back
        procedure, pass(this), public :: pop_front   => deque_object_pop_front
        procedure, pass(this), public :: pop_back    => deque_object_pop_back
        procedure, pass(this), public :: peek_front  => deque_object_peek_front
        procedure, pass(this), public :: peek_back   => deque_object_peek_back
        procedure, pass(this), public :: clear       => deque_object_clear
        procedure, pass(this), public :: size        => deque_object_size
        procedure, pass(this), public :: is_empty    => deque_object_is_empty
        procedure, pass(this), public :: capacity    => deque_object_capacity
        procedure, pass(this), public :: get_iterator => deque_object_get_iterator
        final :: deque_object_finalize
    end type
    interface push_front
        module procedure :: deque_object_push_front
    end interface
    interface push_back
        module procedure :: deque_object_push_back
    end interface
    interface pop_front
        module procedure :: deque_object_pop_front
    end interface
    interface pop_back
        module procedure :: deque_object_pop_back
    end interface
    interface peek_front
        module procedure :: deque_object_peek_front
    end interface
    interface peek_back
        module procedure :: deque_object_peek_back
    end interface
    interface clear
        module procedure :: deque_object_clear
    end interface
    interface size
        module procedure :: deque_object_size
    end interface
    interface is_empty
        module procedure :: deque_object_is_empty
    end interface
    interface capacity
        module procedure :: deque_object_capacity
    end interface
    interface get_iterator
        module procedure :: deque_object_get_iterator
    end interface
    interface deque_object
        module procedure :: deque_object_from_array
        module procedure :: deque_object_from_iterable
    end interface
contains
    function deque_object_from_array(values) result(this)

        class(object), intent(in) :: values(:)

        type(deque_object) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_object_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_object) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            class is (object)
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_object_push_front(this,value)
        class(deque_object), intent(inout) :: this

        class(object), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_object_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        allocate(this%items(this%head)%value,source=value)

        this%used = this%used + 1
    end subroutine
    subroutine deque_object_push_back(this,value)
        class(deque_object), intent(inout) :: this

        class(object), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_object_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        allocate(this%items(index)%value,source=value)

        this%used = this%used + 1
    end subroutine
    function deque_object_pop_front(this) result(value)
        class(deque_object), intent(inout) :: this

        class(object), allocatable :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        call move_alloc(this%items(this%head)%value, value)

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_object_pop_back(this) result(value)
        class(deque_object), intent(inout) :: this

        class(object), allocatable :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        call move_alloc(this%items(index)%value, value)

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_object_peek_front(this) result(value)
        class(deque_object), intent(in) :: this

        class(object), allocatable :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
        associate (item => this%items(this%head)%value)
            allocate(value, source=item)
        end associate

    end function
    function deque_object_peek_back(this) result(value)
        class(deque_object), intent(in) :: this

        class(object), allocatable :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
        associate (item => this%items(index)%value)
            allocate(value, source=item)
        end associate

    end function
    subroutine deque_object_clear(this)
        class(deque_object), intent(inout) :: this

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

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_object_size(this)
        class(deque_object), intent(in) :: this
        deque_object_size = this%used
    end function
    pure logical function deque_object_is_empty(this)
        class(deque_object), intent(in) :: this
        deque_object_is_empty = this%used == 0
    end function
    pure integer function deque_object_capacity(this)
        class(deque_object), intent(in) :: this
        if (allocated(this%items)) then
            deque_object_capacity = size(this%items)
        else
            deque_object_capacity = 0
        end if
    end function
    subroutine deque_object_grow(this)
        class(deque_object), intent(inout) :: this

        type(deque_object_item), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            call move_alloc(old(index)%value,this%items(i)%value)

        end do
        this%head = 1
    end subroutine
    function deque_object_get_iterator(this) result(it)
        class(deque_object), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_object_iterator::it)
        select type(it)
        type is (deque_object_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_object_iterator_move_next(this)
        class(deque_object_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_object_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)%value

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_object_iterator_move_next = .true.
    end function
    subroutine deque_object_iterator_reset(this)
        class(deque_object_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_object_iterator_assign(lhs,rhs)
        class(deque_object_iterator), intent(out) :: lhs
        type(deque_object_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_object_iterator_finalize(this)
        type(deque_object_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_object_finalize(this)
        type(deque_object), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_deque_any
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, private :: deque_any_item
        class(*), allocatable :: value
    end type

    type, extends(iterator), public :: deque_any_iterator
    private
        class(deque_any), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_any_iterator_move_next
        procedure, pass(this), public :: reset     => deque_any_iterator_reset
        procedure, pass(lhs), private :: assign => deque_any_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_any_iterator_finalize
    end type
    type, extends(iterable), public :: deque_any
    private

        type(deque_any_item), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_any_push_front
        procedure, pass(this), public :: push_back   => deque_any_push_back
        procedure, pass(this), public :: pop_front   => deque_any_pop_front
        procedure, pass(this), public :: pop_back    => deque_any_pop_back
        procedure, pass(this), public :: peek_front  => deque_any_peek_front
        procedure, pass(this), public :: peek_back   => deque_any_peek_back
        procedure, pass(this), public :: clear       => deque_any_clear
        procedure, pass(this), public :: size        => deque_any_size
        procedure, pass(this), public :: is_empty    => deque_any_is_empty
        procedure, pass(this), public :: capacity    => deque_any_capacity
        procedure, pass(this), public :: get_iterator => deque_any_get_iterator
        final :: deque_any_finalize
    end type
    interface push_front
        module procedure :: deque_any_push_front
    end interface
    interface push_back
        module procedure :: deque_any_push_back
    end interface
    interface pop_front
        module procedure :: deque_any_pop_front
    end interface
    interface pop_back
        module procedure :: deque_any_pop_back
    end interface
    interface peek_front
        module procedure :: deque_any_peek_front
    end interface
    interface peek_back
        module procedure :: deque_any_peek_back
    end interface
    interface clear
        module procedure :: deque_any_clear
    end interface
    interface size
        module procedure :: deque_any_size
    end interface
    interface is_empty
        module procedure :: deque_any_is_empty
    end interface
    interface capacity
        module procedure :: deque_any_capacity
    end interface
    interface get_iterator
        module procedure :: deque_any_get_iterator
    end interface
    interface deque_any
        module procedure :: deque_any_from_array
        module procedure :: deque_any_from_iterable
    end interface
contains
    function deque_any_from_array(values) result(this)

        class(*), intent(in) :: values(:)

        type(deque_any) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_any_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_any) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            call this%push_back(it%current)

        end do
    end function
    subroutine deque_any_push_front(this,value)
        class(deque_any), intent(inout) :: this

        class(*), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_any_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        allocate(this%items(this%head)%value,source=value)

        this%used = this%used + 1
    end subroutine
    subroutine deque_any_push_back(this,value)
        class(deque_any), intent(inout) :: this

        class(*), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_any_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        allocate(this%items(index)%value,source=value)

        this%used = this%used + 1
    end subroutine
    function deque_any_pop_front(this) result(value)
        class(deque_any), intent(inout) :: this

        class(*), allocatable :: value

!private
        integer :: capacity
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        if (allocated(this%items(this%head)%value)) then
            select type (v => this%items(this%head)%value)
            type is (character(*))
                allocate(value, source = v)
                deallocate(this%items(this%head)%value)
            class default
                call move_alloc(this%items(this%head)%value, value)
            end select
        end if

        capacity = size(this%items)
        this%head = modulo(this%head,capacity) + 1
        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_any_pop_back(this) result(value)
        class(deque_any), intent(inout) :: this

        class(*), allocatable :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

        if (allocated(this%items(index)%value)) then
            select type (v => this%items(index)%value)
            type is (character(*))
                allocate(value, source = v)
                deallocate(this%items(index)%value)
            class default
                call move_alloc(this%items(index)%value, value)
            end select
        end if

        this%used = this%used - 1
        if (this%used == 0) then
            this%head = 1
        end if
    end function
    function deque_any_peek_front(this) result(value)
        class(deque_any), intent(in) :: this

        class(*), allocatable :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
        associate (item => this%items(this%head)%value)
            allocate(value, source=item)
        end associate

    end function
    function deque_any_peek_back(this) result(value)
        class(deque_any), intent(in) :: this

        class(*), allocatable :: value

!private
        integer :: capacity
        integer :: index
        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 2,capacity) + 1

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
        associate (item => this%items(index)%value)
            allocate(value, source=item)
        end associate

    end function
    subroutine deque_any_clear(this)
        class(deque_any), intent(inout) :: this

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

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_any_size(this)
        class(deque_any), intent(in) :: this
        deque_any_size = this%used
    end function
    pure logical function deque_any_is_empty(this)
        class(deque_any), intent(in) :: this
        deque_any_is_empty = this%used == 0
    end function
    pure integer function deque_any_capacity(this)
        class(deque_any), intent(in) :: this
        if (allocated(this%items)) then
            deque_any_capacity = size(this%items)
        else
            deque_any_capacity = 0
        end if
    end function
    subroutine deque_any_grow(this)
        class(deque_any), intent(inout) :: this

        type(deque_any_item), allocatable :: old(:)

!private
        integer :: i, index, old_capacity, new_capacity
        call move_alloc(this%items,old)
        old_capacity = size(old)
        new_capacity = max(8,2*old_capacity)
        allocate(this%items(new_capacity))
        do i = 1,this%used
            index = modulo(this%head + i - 2,old_capacity) + 1

            call move_alloc(old(index)%value,this%items(i)%value)

        end do
        this%head = 1
    end subroutine
    function deque_any_get_iterator(this) result(it)
        class(deque_any), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_any_iterator::it)
        select type(it)
        type is (deque_any_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_any_iterator_move_next(this)
        class(deque_any_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_any_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)%value

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_any_iterator_move_next = .true.
    end function
    subroutine deque_any_iterator_reset(this)
        class(deque_any_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_any_iterator_assign(lhs,rhs)
        class(deque_any_iterator), intent(out) :: lhs
        type(deque_any_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_any_iterator_finalize(this)
        type(deque_any_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_any_finalize(this)
        type(deque_any), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_deque
    use collections_deque_int8
    use collections_deque_int16
    use collections_deque_int32
    use collections_deque_int64
    use collections_deque_real32
    use collections_deque_real64
#ifdef _R16
    use collections_deque_real128
#endif
    use collections_deque_complex32
    use collections_deque_complex64
#ifdef _R16
    use collections_deque_complex128
#endif
    use collections_deque_logical
    use collections_deque_string
    use collections_deque_object
    use collections_deque_equatable
    use collections_deque_any
end module

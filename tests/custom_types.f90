! Custom element types and their collection instantiations, used by
! test_custom_types.f90.
!
! custom_types.f90 is generated from custom_types.t90 (edit the .t90, then regenerate):
!
!   ./tools/Update-Collections.ps1 -Name custom_types

!> Plain derived type with a type-bound operator(==).
module test_custom_point
    implicit none; private

    type, public :: point
        integer :: x = 0
        integer :: y = 0
    contains
        procedure, private :: point_equals
        generic :: operator(==) => point_equals
    end type

contains

    elemental logical function point_equals(lhs, rhs)
        class(point), intent(in) :: lhs
        class(point), intent(in) :: rhs

        point_equals = lhs%x == rhs%x .and. lhs%y == rhs%y
    end function
end module

!> Derived type extending object.
!! Only `id` takes part in equality and hashing; `note` is deliberately ignored,
!! so two tags can be equal while having different storage bytes. Hashed
!! collections must therefore go through get_hash() rather than the raw bytes.
module test_custom_tag
    use, intrinsic :: iso_fortran_env, only: i8 => int64
    use collections_object, only: object
    use collections_equatable, only: equatable
    implicit none; private

    type, extends(object), public :: tag
        integer :: id = 0
        integer :: note = 0
    contains
        procedure :: equals => tag_equals
        procedure :: to_string => tag_to_string
        procedure :: get_hash => tag_get_hash
    end type

!> Number of get_hash() calls, used to check the hashing path.
    integer, public :: tag_hash_calls = 0

contains

    logical function tag_equals(lhs, rhs)
        class(tag), intent(in) :: lhs
        class(equatable), intent(in) :: rhs

        tag_equals = .false.
        select type (rhs)
        class is (tag)
            tag_equals = lhs%id == rhs%id
        end select
    end function

    function tag_to_string(this) result(str)
        class(tag), intent(in) :: this
        character(:), allocatable :: str

        allocate(character(20) :: str)
        write(str, '(I0)') this%id
        str = trim(adjustl(str))
    end function

    integer(i8) function tag_get_hash(this)
        class(tag), intent(in) :: this

        tag_hash_calls = tag_hash_calls + 1
        tag_get_hash = int(this%id, i8)
    end function
end module

module collections_deque_point
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object
    use collections_equatable, only : equatable
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable

	use test_custom_point, only: point

    implicit none; private
    public :: iterator, push_front, push_back, &
              pop_front, pop_back, peek_front, &
              peek_back, clear, size, is_empty, &
              capacity, get_iterator

    type, extends(iterator), public :: deque_point_iterator
    private
        class(deque_point), pointer :: deque => null()
        integer :: index = 0
        integer :: remaining = 0
    contains
        procedure, pass(this), public :: move_next => deque_point_iterator_move_next
        procedure, pass(this), public :: reset     => deque_point_iterator_reset
        procedure, pass(lhs), private :: assign => deque_point_iterator_assign
        generic :: assignment(=) => assign
        final :: deque_point_iterator_finalize
    end type
    type, extends(iterable), public :: deque_point
    private

        type(point), allocatable :: items(:)

        integer :: head = 1
        integer :: used = 0
    contains
        procedure, pass(this), public :: push_front  => deque_point_push_front
        procedure, pass(this), public :: push_back   => deque_point_push_back
        procedure, pass(this), public :: pop_front   => deque_point_pop_front
        procedure, pass(this), public :: pop_back    => deque_point_pop_back
        procedure, pass(this), public :: peek_front  => deque_point_peek_front
        procedure, pass(this), public :: peek_back   => deque_point_peek_back
        procedure, pass(this), public :: clear       => deque_point_clear
        procedure, pass(this), public :: size        => deque_point_size
        procedure, pass(this), public :: is_empty    => deque_point_is_empty
        procedure, pass(this), public :: capacity    => deque_point_capacity
        procedure, pass(this), public :: get_iterator => deque_point_get_iterator
        final :: deque_point_finalize
    end type
    interface push_front
        module procedure :: deque_point_push_front
    end interface
    interface push_back
        module procedure :: deque_point_push_back
    end interface
    interface pop_front
        module procedure :: deque_point_pop_front
    end interface
    interface pop_back
        module procedure :: deque_point_pop_back
    end interface
    interface peek_front
        module procedure :: deque_point_peek_front
    end interface
    interface peek_back
        module procedure :: deque_point_peek_back
    end interface
    interface clear
        module procedure :: deque_point_clear
    end interface
    interface size
        module procedure :: deque_point_size
    end interface
    interface is_empty
        module procedure :: deque_point_is_empty
    end interface
    interface capacity
        module procedure :: deque_point_capacity
    end interface
    interface get_iterator
        module procedure :: deque_point_get_iterator
    end interface
    interface deque_point
        module procedure :: deque_point_from_array
        module procedure :: deque_point_from_iterable
    end interface
contains
    function deque_point_from_array(values) result(this)

        type(point), intent(in) :: values(:)

        type(deque_point) :: this
        integer :: i
        do i = 1, size(values)
            call this%push_back(values(i))
        end do
    end function
    function deque_point_from_iterable(source) result(this)
        class(iterable), intent(in) :: source
        type(deque_point) :: this
        class(iterator), allocatable :: it
        it = source%get_iterator()
        do while (it%move_next())

            select type (value => it%current)
            type is (point)
                call this%push_back(value)
            class default
                error stop "DEQUE_TYPE_NAME(T)" // &
                    ": incompatible element type"
            end select

        end do
    end function
    subroutine deque_point_push_front(this,value)
        class(deque_point), intent(inout) :: this

        type(point), intent(in) :: value

!private
        integer :: capacity
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_point_grow(this)
        end if
        capacity = size(this%items)
        this%head = modulo(this%head - 2,capacity) + 1

        this%items(this%head) = value

        this%used = this%used + 1
    end subroutine
    subroutine deque_point_push_back(this,value)
        class(deque_point), intent(inout) :: this

        type(point), intent(in) :: value

!private
        integer :: capacity
        integer :: index
        if (.not. allocated(this%items)) then
            allocate(this%items(8))
            this%head = 1
        else if (this%used == size(this%items)) then
            call deque_point_grow(this)
        end if
        capacity = size(this%items)
        index = modulo(this%head + this%used - 1,capacity) + 1

        this%items(index) = value

        this%used = this%used + 1
    end subroutine
    function deque_point_pop_front(this) result(value)
        class(deque_point), intent(inout) :: this

        type(point) :: value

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
    function deque_point_pop_back(this) result(value)
        class(deque_point), intent(inout) :: this

        type(point) :: value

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
    function deque_point_peek_front(this) result(value)
        class(deque_point), intent(in) :: this

        type(point) :: value

        if (this%used == 0) then
            error stop "DEQUE_TYPE_NAME(T)" // ": deque is empty"
        end if

        value = this%items(this%head)

    end function
    function deque_point_peek_back(this) result(value)
        class(deque_point), intent(in) :: this

        type(point) :: value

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
    subroutine deque_point_clear(this)
        class(deque_point), intent(inout) :: this

        this%used = 0
        this%head = 1
    end subroutine
    pure integer function deque_point_size(this)
        class(deque_point), intent(in) :: this
        deque_point_size = this%used
    end function
    pure logical function deque_point_is_empty(this)
        class(deque_point), intent(in) :: this
        deque_point_is_empty = this%used == 0
    end function
    pure integer function deque_point_capacity(this)
        class(deque_point), intent(in) :: this
        if (allocated(this%items)) then
            deque_point_capacity = size(this%items)
        else
            deque_point_capacity = 0
        end if
    end function
    subroutine deque_point_grow(this)
        class(deque_point), intent(inout) :: this

        type(point), allocatable :: old(:)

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
    function deque_point_get_iterator(this) result(it)
        class(deque_point), target, intent(in) :: this
        class(iterator), allocatable :: it
        allocate(deque_point_iterator::it)
        select type(it)
        type is (deque_point_iterator)
            it%deque => this
            it%index = this%head
            it%remaining = this%used
            nullify(it%current)
        end select
    end function
    logical function deque_point_iterator_move_next(this)
        class(deque_point_iterator), target, intent(inout) :: this
        integer :: capacity
        deque_point_iterator_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%deque)) return
        if (this%remaining <= 0) return
        capacity = size(this%deque%items)

            this%current => this%deque%items(this%index)

        this%index = modulo(this%index,capacity) + 1
        this%remaining = this%remaining - 1
        deque_point_iterator_move_next = .true.
    end function
    subroutine deque_point_iterator_reset(this)
        class(deque_point_iterator), intent(inout) :: this
        if (associated(this%deque)) then
            this%index = this%deque%head
            this%remaining = this%deque%used
        else
            this%index = 0
            this%remaining = 0
        end if
        nullify(this%current)
    end subroutine
    subroutine deque_point_iterator_assign(lhs,rhs)
        class(deque_point_iterator), intent(out) :: lhs
        type(deque_point_iterator), intent(in) :: rhs
        lhs%deque => rhs%deque
        lhs%index = rhs%index
        lhs%remaining = rhs%remaining
        lhs%current => rhs%current
    end subroutine
    subroutine deque_point_iterator_finalize(this)
        type(deque_point_iterator), intent(inout) :: this
        nullify(this%current)
        nullify(this%deque)
    end subroutine
    subroutine deque_point_finalize(this)
        type(deque_point), intent(inout) :: this
        if (allocated(this%items)) deallocate(this%items)
        this%head = 1
        this%used = 0
    end subroutine
end module

module collections_list_point
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

	use test_custom_point, only: point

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

	type, extends(iterator), public :: list_point_iterator
	private
		class(list_point), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_point_iterator_move_next
		procedure, pass(this), public :: reset     => list_point_iterator_reset
		procedure, pass(lhs), private :: assign => list_point_iterator_assign
		generic :: assignment(=) => assign
		final :: list_point_iterator_finalize
	end type

	type, extends(iterable), public :: list_point
	private

		type(point), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_point_add
		procedure, pass(this), public :: insert       => list_point_insert
		procedure, pass(this), public :: remove       => list_point_remove
		procedure, pass(this), public :: remove_at    => list_point_remove_at
		procedure, pass(this), public :: contains     => list_point_contains
		procedure, pass(this), public :: at           => list_point_at
		procedure, pass(this), public :: get          => list_point_get
		procedure, pass(this), public :: set          => list_point_set
		procedure, pass(this), public :: clear        => list_point_clear
		procedure, pass(this), public :: size         => list_point_size
		procedure, pass(this), public :: is_empty     => list_point_is_empty
		procedure, pass(this), public :: capacity     => list_point_capacity
		procedure, pass(this), public :: get_iterator => list_point_get_iterator
		final :: list_point_finalize
	end type

	interface add
		module procedure :: list_point_add
	end interface

	interface insert
		module procedure :: list_point_insert
	end interface

	interface remove
		module procedure :: list_point_remove
	end interface

	interface remove_at
		module procedure :: list_point_remove_at
	end interface

	interface contains
		module procedure :: list_point_contains
	end interface

	interface at
		module procedure :: list_point_at
	end interface

	interface get
		module procedure :: list_point_get
	end interface

	interface set
		module procedure :: list_point_set
	end interface

	interface clear
		module procedure :: list_point_clear
	end interface

	interface size
		module procedure :: list_point_size
	end interface

	interface is_empty
		module procedure :: list_point_is_empty
	end interface

	interface capacity
		module procedure :: list_point_capacity
	end interface

	interface get_iterator
		module procedure :: list_point_get_iterator
	end interface

	interface list_point
		module procedure :: list_point_from_array
		module procedure :: list_point_from_iterable
	end interface

contains

	function list_point_from_array(values) result(this)

		type(point), intent(in) :: values(:)

		type(list_point) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_point_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_point) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (point)
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_point_add(this,value)
		class(list_point), intent(inout) :: this

		type(point), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_point_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_point_insert(this,index,value)
		class(list_point), intent(inout) :: this
		integer, intent(in) :: index

		type(point), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_point_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_point_remove(this,value)
		class(list_point), intent(inout) :: this

		type(point), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_point_remove_at(this,index)
		class(list_point), intent(inout) :: this
		integer, intent(in) :: index
!private
		integer :: i

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (index < this%used) then
			this%items(index:this%used-1) = this%items(index+1:this%used)
		end if

		this%used = this%used - 1
	end subroutine

	logical function list_point_contains(this,value)
		class(list_point), intent(in) :: this

		type(point), intent(in) :: value

!private
		integer :: i

		list_point_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				list_point_contains = .true.
				return
			end if
		end do
	end function

	function list_point_at(this,index) result(value)
		class(list_point), target, intent(in) :: this
		integer, intent(in) :: index
		type(point), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_point_get(this,index) result(value)
		class(list_point), intent(in) :: this
		integer, intent(in) :: index

		type(point) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_point_set(this,index,value)
		class(list_point), intent(inout) :: this
		integer, intent(in) :: index

		type(point), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_point_clear(this)
		class(list_point), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_point_size(this)
		class(list_point), intent(in) :: this

		list_point_size = this%used
	end function

	pure logical function list_point_is_empty(this)
		class(list_point), intent(in) :: this

		list_point_is_empty = this%used == 0
	end function

	pure integer function list_point_capacity(this)
		class(list_point), intent(in) :: this

		if (allocated(this%items)) then
			list_point_capacity = size(this%items)
		else
			list_point_capacity = 0
		end if
	end function

	subroutine list_point_grow(this)
		class(list_point), intent(inout) :: this
!private

		type(point), allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_point_get_iterator(this) result(it)
		class(list_point), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_point_iterator :: it)
		select type (it)
		type is (list_point_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_point_iterator_move_next(this)
		class(list_point_iterator), target, intent(inout) :: this

		list_point_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_point_iterator_move_next = .true.
	end function

	subroutine list_point_iterator_reset(this)
		class(list_point_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_point_iterator_assign(lhs,rhs)
		class(list_point_iterator), intent(out) :: lhs
		type(list_point_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_point_iterator_finalize(this)
		type(list_point_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_point_finalize(this)
		type(list_point), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_queue_point
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

	use test_custom_point, only: point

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

	type, extends(iterator), public :: queue_point_iterator
	private
		class(queue_point), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_point_iterator_move_next
		procedure, pass(this), public :: reset     => queue_point_iterator_reset
		procedure, pass(lhs), private :: assign => queue_point_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_point_iterator_finalize
	end type

	type, extends(iterable), public :: queue_point
	private

		type(point), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_point_enqueue
		procedure, pass(this), public :: dequeue     => queue_point_dequeue
		procedure, pass(this), public :: peek        => queue_point_peek
		procedure, pass(this), public :: clear       => queue_point_clear
		procedure, pass(this), public :: size        => queue_point_size
		procedure, pass(this), public :: is_empty    => queue_point_is_empty
		procedure, pass(this), public :: capacity    => queue_point_capacity
		procedure, pass(this), public :: get_iterator => queue_point_get_iterator
		final :: queue_point_finalize
	end type

	interface enqueue
		module procedure :: queue_point_enqueue
	end interface

	interface dequeue
		module procedure :: queue_point_dequeue
	end interface

	interface peek
		module procedure :: queue_point_peek
	end interface

	interface clear
		module procedure :: queue_point_clear
	end interface

	interface size
		module procedure :: queue_point_size
	end interface

	interface is_empty
		module procedure :: queue_point_is_empty
	end interface

	interface capacity
		module procedure :: queue_point_capacity
	end interface

	interface get_iterator
		module procedure :: queue_point_get_iterator
	end interface

	interface queue_point
		module procedure :: queue_point_from_array
		module procedure :: queue_point_from_iterable
	end interface

contains

	function queue_point_from_array(values) result(this)

		type(point), intent(in) :: values(:)

		type(queue_point) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_point_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_point) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (point)
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_point_enqueue(this,value)
		class(queue_point), intent(inout) :: this

		type(point), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_point_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_point_dequeue(this) result(value)
		class(queue_point), intent(inout) :: this

		type(point) :: value

!private
		integer :: capacity

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

		capacity = size(this%items)

		if (this%used == 1) then
			this%head = 1
		else
			this%head = 1 + mod(this%head,capacity)
		end if

		this%used = this%used - 1

	end function

	function queue_point_peek(this) result(value)
		class(queue_point), intent(in) :: this

		type(point) :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_point_clear(this)
		class(queue_point), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_point_size(this)
		class(queue_point), intent(in) :: this

		queue_point_size = this%used
	end function

	pure logical function queue_point_is_empty(this)
		class(queue_point), intent(in) :: this

		queue_point_is_empty = this%used == 0
	end function

	pure integer function queue_point_capacity(this)
		class(queue_point), intent(in) :: this

		if (allocated(this%items)) then
			queue_point_capacity = size(this%items)
		else
			queue_point_capacity = 0
		end if
	end function

	subroutine queue_point_grow(this)
		class(queue_point), intent(inout) :: this
!private

		type(point), allocatable :: old(:)

		integer :: i, position, new_capacity, old_capacity

		call move_alloc(this%items,old)

		old_capacity = size(old)
		new_capacity = max(8,2*old_capacity)

		allocate(this%items(new_capacity))

		do i = 1,this%used
			position = 1 + mod(this%head - 1 + i - 1,old_capacity)

			this%items(i) = old(position)

		end do

		this%head = 1

	end subroutine

	function queue_point_get_iterator(this) result(it)
		class(queue_point), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_point_iterator :: it)
		select type(it)
		type is (queue_point_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_point_iterator_move_next(this)
		class(queue_point_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_point_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_point_iterator_move_next = .true.
	end function

	subroutine queue_point_iterator_reset(this)
		class(queue_point_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_point_iterator_assign(lhs,rhs)
		class(queue_point_iterator), intent(out) :: lhs
		type(queue_point_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_point_iterator_finalize(this)
		type(queue_point_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_point_finalize(this)
		type(queue_point), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_stack_point
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

	use test_custom_point, only: point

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

	type, extends(iterator), public :: stack_point_iterator
		private
		class(stack_point), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_point_iterator_move_next
		procedure, pass(this), public :: reset     => stack_point_iterator_reset

		procedure, pass(lhs), private :: assign => stack_point_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_point_iterator_finalize
	end type

	type, extends(iterable), public :: stack_point
	private

		type(point), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_point_push
		procedure, pass(this), public :: pop          => stack_point_pop
		procedure, pass(this), public :: peek         => stack_point_peek
		procedure, pass(this), public :: clear        => stack_point_clear
		procedure, pass(this), public :: size         => stack_point_size
		procedure, pass(this), public :: is_empty     => stack_point_is_empty
		procedure, pass(this), public :: capacity     => stack_point_capacity
		procedure, pass(this), public :: get_iterator  => stack_point_get_iterator
		final :: stack_point_finalize
	end type

	interface push
		module procedure :: stack_point_push
	end interface

	interface pop
		module procedure :: stack_point_pop
	end interface

	interface peek
		module procedure :: stack_point_peek
	end interface

	interface clear
		module procedure :: stack_point_clear
	end interface

	interface size
		module procedure :: stack_point_size
	end interface

	interface is_empty
		module procedure :: stack_point_is_empty
	end interface

	interface capacity
		module procedure :: stack_point_capacity
	end interface

	interface get_iterator
		module procedure :: stack_point_get_iterator
	end interface

	interface stack_point
		module procedure :: stack_point_from_array
		module procedure :: stack_point_from_iterable
	end interface

contains

	function stack_point_from_array(values) result(this)

		type(point), intent(in) :: values(:)

		type(stack_point) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_point_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_point) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (point)
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_point_push(this, value)
		class(stack_point), intent(inout) :: this

		type(point), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_point_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_point_pop(this) result(value)
		class(stack_point), intent(inout) :: this

		type(point) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_point_peek(this) result(value)
		class(stack_point), intent(in) :: this

		type(point) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_point_clear(this)
		class(stack_point), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_point_size(this)
		class(stack_point), intent(in) :: this

		stack_point_size = this%used
	end function

	pure logical function stack_point_is_empty(this)
		class(stack_point), intent(in) :: this

		stack_point_is_empty = this%used == 0
	end function

	pure integer function stack_point_capacity(this)
		class(stack_point), intent(in) :: this

		if (allocated(this%items)) then
			stack_point_capacity = size(this%items)
		else
			stack_point_capacity = 0
		end if
	end function

	subroutine stack_point_grow(this)
		class(stack_point), intent(inout) :: this

		type(point), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_point_get_iterator(this) result(it)
		class(stack_point), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_point_iterator :: it)
		select type(it)
		type is (stack_point_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_point_iterator_move_next(this)
		class(stack_point_iterator), target, intent(inout) :: this

		stack_point_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_point_iterator_move_next = .true.
	end function

	subroutine stack_point_iterator_reset(this)
		class(stack_point_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_point_iterator_assign(lhs,rhs)
		class(stack_point_iterator), intent(out) :: lhs
		type(stack_point_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_point_iterator_finalize(this)
		type(stack_point_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_point_finalize(this)
		type(stack_point), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_set_point
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

	use collections_object, only : object_hash => hash

	use test_custom_point, only: point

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

	type, private :: set_point_item
		type(point) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_point_iterator
	private
		class(set_point), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_point_iterator_move_next
		procedure, pass(this), public :: reset => set_point_iterator_reset
		procedure, pass(lhs), private :: assign => set_point_iterator_assign
		generic :: assignment(=) => assign
		final :: set_point_iterator_finalize
	end type

	type, extends(iterable), public :: set_point
	private
		type(set_point_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_point_add
		procedure, pass(this), public :: remove => set_point_remove
		procedure, pass(this), public :: contains => set_point_contains
		procedure, pass(this), public :: clear => set_point_clear
		procedure, pass(this), public :: size => set_point_size
		procedure, pass(this), public :: is_empty => set_point_is_empty
		procedure, pass(this), public :: capacity => set_point_capacity
		procedure, pass(this), public :: get_iterator => set_point_get_iterator
		final :: set_point_finalize
	end type

	interface add
		module procedure :: set_point_add
	end interface

	interface remove
		module procedure :: set_point_remove
	end interface

	interface contains
		module procedure :: set_point_contains
	end interface

	interface clear
		module procedure :: set_point_clear
	end interface

	interface size
		module procedure :: set_point_size
	end interface

	interface is_empty
		module procedure :: set_point_is_empty
	end interface

	interface capacity
		module procedure :: set_point_capacity
	end interface

	interface get_iterator
		module procedure :: set_point_get_iterator
	end interface

	interface set_point
		module procedure :: set_point_from_array
		module procedure :: set_point_from_iterable
	end interface

contains

	function set_point_from_array(values) result(this)

		type(point), intent(in) :: values(:)

		type(set_point) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_point_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_point) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (point)
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_point_hash(key) result(hash)
		type(point), intent(in) :: key
!private
		integer(i8) :: hash

		hash = object_hash(key)

	end function

	logical function set_point_key_equal(lhs, rhs) result(equal)
		type(point), intent(in) :: lhs
		type(point), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_point_bucket(this, hash) result(bucket)
		class(set_point), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_point_find_slot(this, key, hash) result(slot)
		class(set_point), intent(in) :: this
		type(point), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_point_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_point_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_point_contains(this, key)
		class(set_point), intent(in) :: this
		type(point), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_point_hash(key)

		set_point_contains = set_point_find_slot(this, key, hash) /= 0
	end function

	subroutine set_point_add(this, key)
		class(set_point), intent(inout) :: this
		type(point), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_point_hash(key)

		slot = set_point_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_point_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_point_grow(this)
		end if

		slot = set_point_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_point_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_point_free_slot(this) result(slot)
		class(set_point), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_point_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_point_remove(this, key)
		class(set_point), intent(inout) :: this
		type(point), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_point_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_point_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_point_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_point_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_point_release(this, slot)
		class(set_point), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_point_clear(this)
		class(set_point), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_point_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_point_size(this)
		class(set_point), intent(in) :: this

		set_point_size = this%used
	end function

	pure logical function set_point_is_empty(this)
		class(set_point), intent(in) :: this

		set_point_is_empty = this%used == 0
	end function

	pure integer function set_point_capacity(this)
		class(set_point), intent(in) :: this

		if (allocated(this%items)) then
			set_point_capacity = size(this%items)
		else
			set_point_capacity = 0
		end if
	end function

	subroutine set_point_allocate(this, capacity)
		class(set_point), intent(inout) :: this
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

	subroutine set_point_grow(this)
		class(set_point), intent(inout) :: this
!private
		type(set_point_item), allocatable :: old(:)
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

			this%items(i)%key = old(i)%key

			bucket = set_point_bucket(this, this%items(i)%hash)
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

	function set_point_get_iterator(this) result(it)
		class(set_point), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_point_iterator :: it)
		select type(it)
		type is (set_point_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_point_iterator_move_next(this)
		class(set_point_iterator), target, intent(inout) :: this
!private
		set_point_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_point_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_point_iterator_reset(this)
		class(set_point_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_point_iterator_assign(lhs, rhs)
		class(set_point_iterator), intent(out) :: lhs
		type(set_point_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_point_iterator_finalize(this)
		type(set_point_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_point_finalize(this)
		type(set_point), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_point_release(this, i)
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

module collections_set_tag
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

	use collections_object, only : object_hash => hash

	use test_custom_tag, only: tag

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

	type, private :: set_tag_item
		type(tag) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_tag_iterator
	private
		class(set_tag), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_tag_iterator_move_next
		procedure, pass(this), public :: reset => set_tag_iterator_reset
		procedure, pass(lhs), private :: assign => set_tag_iterator_assign
		generic :: assignment(=) => assign
		final :: set_tag_iterator_finalize
	end type

	type, extends(iterable), public :: set_tag
	private
		type(set_tag_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_tag_add
		procedure, pass(this), public :: remove => set_tag_remove
		procedure, pass(this), public :: contains => set_tag_contains
		procedure, pass(this), public :: clear => set_tag_clear
		procedure, pass(this), public :: size => set_tag_size
		procedure, pass(this), public :: is_empty => set_tag_is_empty
		procedure, pass(this), public :: capacity => set_tag_capacity
		procedure, pass(this), public :: get_iterator => set_tag_get_iterator
		final :: set_tag_finalize
	end type

	interface add
		module procedure :: set_tag_add
	end interface

	interface remove
		module procedure :: set_tag_remove
	end interface

	interface contains
		module procedure :: set_tag_contains
	end interface

	interface clear
		module procedure :: set_tag_clear
	end interface

	interface size
		module procedure :: set_tag_size
	end interface

	interface is_empty
		module procedure :: set_tag_is_empty
	end interface

	interface capacity
		module procedure :: set_tag_capacity
	end interface

	interface get_iterator
		module procedure :: set_tag_get_iterator
	end interface

	interface set_tag
		module procedure :: set_tag_from_array
		module procedure :: set_tag_from_iterable
	end interface

contains

	function set_tag_from_array(values) result(this)

		type(tag), intent(in) :: values(:)

		type(set_tag) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_tag_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_tag) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (tag)
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_tag_hash(key) result(hash)
		type(tag), intent(in) :: key
!private
		integer(i8) :: hash

		hash = object_hash(key)

	end function

	logical function set_tag_key_equal(lhs, rhs) result(equal)
		type(tag), intent(in) :: lhs
		type(tag), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_tag_bucket(this, hash) result(bucket)
		class(set_tag), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_tag_find_slot(this, key, hash) result(slot)
		class(set_tag), intent(in) :: this
		type(tag), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_tag_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_tag_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_tag_contains(this, key)
		class(set_tag), intent(in) :: this
		type(tag), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_tag_hash(key)

		set_tag_contains = set_tag_find_slot(this, key, hash) /= 0
	end function

	subroutine set_tag_add(this, key)
		class(set_tag), intent(inout) :: this
		type(tag), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_tag_hash(key)

		slot = set_tag_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_tag_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_tag_grow(this)
		end if

		slot = set_tag_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_tag_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_tag_free_slot(this) result(slot)
		class(set_tag), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_tag_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_tag_remove(this, key)
		class(set_tag), intent(inout) :: this
		type(tag), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_tag_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_tag_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_tag_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_tag_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_tag_release(this, slot)
		class(set_tag), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_tag_clear(this)
		class(set_tag), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_tag_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_tag_size(this)
		class(set_tag), intent(in) :: this

		set_tag_size = this%used
	end function

	pure logical function set_tag_is_empty(this)
		class(set_tag), intent(in) :: this

		set_tag_is_empty = this%used == 0
	end function

	pure integer function set_tag_capacity(this)
		class(set_tag), intent(in) :: this

		if (allocated(this%items)) then
			set_tag_capacity = size(this%items)
		else
			set_tag_capacity = 0
		end if
	end function

	subroutine set_tag_allocate(this, capacity)
		class(set_tag), intent(inout) :: this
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

	subroutine set_tag_grow(this)
		class(set_tag), intent(inout) :: this
!private
		type(set_tag_item), allocatable :: old(:)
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

			this%items(i)%key = old(i)%key

			bucket = set_tag_bucket(this, this%items(i)%hash)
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

	function set_tag_get_iterator(this) result(it)
		class(set_tag), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_tag_iterator :: it)
		select type(it)
		type is (set_tag_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_tag_iterator_move_next(this)
		class(set_tag_iterator), target, intent(inout) :: this
!private
		set_tag_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_tag_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_tag_iterator_reset(this)
		class(set_tag_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_tag_iterator_assign(lhs, rhs)
		class(set_tag_iterator), intent(out) :: lhs
		type(set_tag_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_tag_iterator_finalize(this)
		type(set_tag_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_tag_finalize(this)
		type(set_tag), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_tag_release(this, i)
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

module collections_map_point_point
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable
	use collections_common, only: function_selector

	use collections_object, only : object_hash => hash

	use test_custom_point, only: point

	use test_custom_point, only: point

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

	type, public :: map_point_point_pair
		type(point) :: key
		type(point) :: value
	end type

	type, private :: map_point_point_item
		type(map_point_point_pair) :: pair
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: map_point_point_iterator
	private
		class(map_point_point), pointer :: map => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => map_point_point_iterator_move_next
		procedure, pass(this), public :: reset => map_point_point_iterator_reset
		procedure, pass(lhs), private :: assign => map_point_point_iterator_assign
		generic :: assignment(=) => assign
		final :: map_point_point_iterator_finalize
	end type

	type, extends(iterable), public :: map_point_point
	private
		type(map_point_point_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => map_point_point_add
		procedure, pass(this), public :: remove => map_point_point_remove
		procedure, pass(this), public :: contains => map_point_point_contains
		procedure, pass(this), public :: find => map_point_point_find
		procedure, pass(this), public :: get => map_point_point_get
		procedure, pass(this), public :: clear => map_point_point_clear
		procedure, pass(this), public :: size => map_point_point_size
		procedure, pass(this), public :: is_empty => map_point_point_is_empty
		procedure, pass(this), public :: capacity => map_point_point_capacity
		procedure, pass(this), public :: get_iterator => map_point_point_get_iterator
		final :: map_point_point_finalize
	end type

	interface add
		module procedure :: map_point_point_add
	end interface

	interface remove
		module procedure :: map_point_point_remove
	end interface

	interface contains
		module procedure :: map_point_point_contains
	end interface

	interface find
		module procedure :: map_point_point_find
	end interface

	interface get
		module procedure :: map_point_point_get
	end interface

	interface clear
		module procedure :: map_point_point_clear
	end interface

	interface size
		module procedure :: map_point_point_size
	end interface

	interface is_empty
		module procedure :: map_point_point_is_empty
	end interface

	interface capacity
		module procedure :: map_point_point_capacity
	end interface

	interface get_iterator
		module procedure :: map_point_point_get_iterator
	end interface

	interface map_point_point
		module procedure :: map_point_point_from_array
		module procedure :: map_point_point_from_iterable
		module procedure :: map_point_point_from_array_selector
		module procedure :: map_point_point_from_iterable_selector
	end interface

contains

	function map_point_point_from_array(values) result(this)
    	type(map_point_point) :: this
		type(map_point_point_pair), intent(in) :: values(:)

		integer :: i

		do i = 1, size(values)
			call this%add(values(i)%key, values(i)%value)
		end do
	end function

	function map_point_point_from_iterable(source) result(this)
		type(map_point_point) :: this
		class(iterable), intent(in) :: source

		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())
			select type (pair => it%current)
			type is (map_point_point_pair)
				call this%add(pair%key, pair%value)
			class default
				error stop "map: iterable element is not a key-value pair"
			end select
		end do
	end function

	function map_point_point_from_array_selector(values, f) result(this)
		type(map_point_point) :: this
		type(point), intent(in) :: values(:)
		procedure(function_selector) :: f
!private
		integer :: i

		do i = 1, size(values)
			select type (key => f(values(i)))

			type is (point)

				call this%add(key, values(i))

			class default

				error stop "map: key element is not compatible"

			end select
		end do
	end function

	function map_point_point_from_iterable_selector(source, f) result(this)
		type(map_point_point) :: this
		class(iterable), intent(in) :: source
		procedure(function_selector) :: f
!private
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())
			select type (key => f(it%current))

			type is (point)

				select type (value => it%current)

				type is (point)

					call this%add(key, value)
				end select

			class default

					error stop "map: key element is not compatible"

			end select
		end do
	end function

	function map_point_point_hash(key) result(hash)
		type(point), intent(in) :: key
		integer(i8) :: hash
!private

		hash = object_hash(key)

	end function

	logical function map_point_point_key_equal(lhs, rhs) result(equal)
		type(point), intent(in) :: lhs
		type(point), intent(in) :: rhs

    equal = lhs == rhs

	end function

	pure integer function map_point_point_bucket(this, hash) result(bucket)
		class(map_point_point), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function map_point_point_find_slot(this, key, hash) result(slot)
		class(map_point_point), intent(in) :: this
		type(point), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket
		integer :: index

		slot = 0

		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return

		bucket = map_point_point_bucket(this, hash)
		index = this%buckets(bucket)

		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (map_point_point_key_equal( &
						this%items(index)%pair%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function map_point_point_contains(this, key)
		class(map_point_point), intent(in) :: this
		type(point), intent(in) :: key
!private
		integer(i8) :: hash

		hash = map_point_point_hash(key)

		map_point_point_contains = &
			map_point_point_find_slot(this, key, hash) /= 0
	end function

	subroutine map_point_point_add(this, key, value)
		class(map_point_point), intent(inout) :: this
		type(point), intent(in) :: key
		type(point), intent(in) :: value
!private
		integer(i8) :: bucket, hash, slot

		hash = map_point_point_hash(key)
		slot = map_point_point_find_slot(this, key, hash)

		if (slot /= 0) then

			this%items(slot)%pair%value = value

			return
		end if

		if (.not. allocated(this%items)) then
			call map_point_point_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call map_point_point_grow(this)
		end if

		slot = map_point_point_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%pair%key = key

		this%items(slot)%pair%value = value

		bucket = map_point_point_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function map_point_point_free_slot(this) result(slot)
		class(map_point_point), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do

		call map_point_point_grow(this)

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "map: no free slot"
	end function

	function map_point_point_find(this, key) result(value)
		class(map_point_point), target, intent(in) :: this
		type(point), intent(in) :: key
		type(point), pointer :: value
!private
		integer(i8) :: hash, slot

		nullify(value)
		hash = map_point_point_hash(key)
		slot = map_point_point_find_slot(this, key, hash)
		if (slot == 0) return

		value => this%items(slot)%pair%value

	end function

	function map_point_point_get(this, key) result(value)
		class(map_point_point), intent(in) :: this
		type(point), intent(in) :: key
		type(point), allocatable :: value
!private
		integer(i8) :: hash, slot

		hash = map_point_point_hash(key)
		slot = map_point_point_find_slot(this, key, hash)
		if (slot == 0) return

		value = this%items(slot)%pair%value

	end function

	subroutine map_point_point_remove(this, key)
		class(map_point_point), intent(inout) :: this
		type(point), intent(in) :: key

		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = map_point_point_hash(key)
		if (this%bucket_count == 0) return
		bucket = map_point_point_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (map_point_point_key_equal( &
						this%items(index)%pair%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call map_point_point_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine map_point_point_release(this, slot)
		class(map_point_point), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine map_point_point_clear(this)
		class(map_point_point), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call map_point_point_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function map_point_point_size(this)
		class(map_point_point), intent(in) :: this

		map_point_point_size = this%used
	end function

	pure logical function map_point_point_is_empty(this)
		class(map_point_point), intent(in) :: this

		map_point_point_is_empty = this%used == 0
	end function

	pure integer function map_point_point_capacity(this)
		class(map_point_point), intent(in) :: this

		if (allocated(this%items)) then
			map_point_point_capacity = size(this%items)
		else
			map_point_point_capacity = 0
		end if
	end function

	subroutine map_point_point_allocate(this, capacity)
		class(map_point_point), intent(inout) :: this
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

	subroutine map_point_point_grow(this)
		class(map_point_point), intent(inout) :: this

		type(map_point_point_item), allocatable :: old(:)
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

			call map_point_point_move_pair(this%items(i)%pair, old(i)%pair)

			bucket = map_point_point_bucket(this, this%items(i)%hash)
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

	subroutine map_point_point_move_pair(lhs, rhs)
		type(map_point_point_pair), intent(inout) :: lhs
		type(map_point_point_pair), intent(inout) :: rhs

		lhs%key = rhs%key

		lhs%value = rhs%value

	end subroutine

	function map_point_point_get_iterator(this) result(it)
		class(map_point_point), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(map_point_point_iterator :: it)
		select type(it)
		type is (map_point_point_iterator)
			it%map => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function map_point_point_iterator_move_next(this)
		class(map_point_point_iterator), target, intent(inout) :: this
!private
		map_point_point_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%map)) return
		do while (this%index <= size(this%map%items))
			if (this%map%items(this%index)%occupied) then
				this%current => this%map%items(this%index)%pair
				this%index = this%index + 1
				map_point_point_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine map_point_point_iterator_reset(this)
		class(map_point_point_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine map_point_point_iterator_assign(lhs, rhs)
		class(map_point_point_iterator), intent(out) :: lhs
		type(map_point_point_iterator), intent(in) :: rhs

		lhs%map => rhs%map
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine map_point_point_iterator_finalize(this)
		type(map_point_point_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%map)
	end subroutine

	subroutine map_point_point_finalize(this)
		type(map_point_point), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call map_point_point_release(this, i)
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

module collections_map_string_point
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable
	use collections_common, only: function_selector

	use test_custom_point, only: point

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

	type, public :: map_string_point_pair
		character(:), allocatable :: key
		type(point) :: value
	end type

	type, private :: map_string_point_item
		type(map_string_point_pair) :: pair
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: map_string_point_iterator
	private
		class(map_string_point), pointer :: map => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => map_string_point_iterator_move_next
		procedure, pass(this), public :: reset => map_string_point_iterator_reset
		procedure, pass(lhs), private :: assign => map_string_point_iterator_assign
		generic :: assignment(=) => assign
		final :: map_string_point_iterator_finalize
	end type

	type, extends(iterable), public :: map_string_point
	private
		type(map_string_point_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => map_string_point_add
		procedure, pass(this), public :: remove => map_string_point_remove
		procedure, pass(this), public :: contains => map_string_point_contains
		procedure, pass(this), public :: find => map_string_point_find
		procedure, pass(this), public :: get => map_string_point_get
		procedure, pass(this), public :: clear => map_string_point_clear
		procedure, pass(this), public :: size => map_string_point_size
		procedure, pass(this), public :: is_empty => map_string_point_is_empty
		procedure, pass(this), public :: capacity => map_string_point_capacity
		procedure, pass(this), public :: get_iterator => map_string_point_get_iterator
		final :: map_string_point_finalize
	end type

	interface add
		module procedure :: map_string_point_add
	end interface

	interface remove
		module procedure :: map_string_point_remove
	end interface

	interface contains
		module procedure :: map_string_point_contains
	end interface

	interface find
		module procedure :: map_string_point_find
	end interface

	interface get
		module procedure :: map_string_point_get
	end interface

	interface clear
		module procedure :: map_string_point_clear
	end interface

	interface size
		module procedure :: map_string_point_size
	end interface

	interface is_empty
		module procedure :: map_string_point_is_empty
	end interface

	interface capacity
		module procedure :: map_string_point_capacity
	end interface

	interface get_iterator
		module procedure :: map_string_point_get_iterator
	end interface

	interface map_string_point
		module procedure :: map_string_point_from_array
		module procedure :: map_string_point_from_iterable
		module procedure :: map_string_point_from_array_selector
		module procedure :: map_string_point_from_iterable_selector
	end interface

contains

	function map_string_point_from_array(values) result(this)
    	type(map_string_point) :: this
		type(map_string_point_pair), intent(in) :: values(:)

		integer :: i

		do i = 1, size(values)
			call this%add(values(i)%key, values(i)%value)
		end do
	end function

	function map_string_point_from_iterable(source) result(this)
		type(map_string_point) :: this
		class(iterable), intent(in) :: source

		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())
			select type (pair => it%current)
			type is (map_string_point_pair)
				call this%add(pair%key, pair%value)
			class default
				error stop "map: iterable element is not a key-value pair"
			end select
		end do
	end function

	function map_string_point_from_array_selector(values, f) result(this)
		type(map_string_point) :: this
		type(point), intent(in) :: values(:)
		procedure(function_selector) :: f
!private
		integer :: i

		do i = 1, size(values)
			select type (key => f(values(i)))

			type is (character(*))

				call this%add(key, values(i))

			class default

				error stop "map: key element is not compatible"

			end select
		end do
	end function

	function map_string_point_from_iterable_selector(source, f) result(this)
		type(map_string_point) :: this
		class(iterable), intent(in) :: source
		procedure(function_selector) :: f
!private
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())
			select type (key => f(it%current))

			type is (character(*))

				select type (value => it%current)

				type is (point)

					call this%add(key, value)
				end select

			class default

					error stop "map: key element is not compatible"

			end select
		end do
	end function

	function map_string_point_hash(key) result(hash)
		character(*), intent(in) :: key
		integer(i8) :: hash
!private

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function map_string_point_key_equal(lhs, rhs) result(equal)
		character(*), intent(in) :: lhs
		character(*), intent(in) :: rhs

    equal = lhs == rhs

	end function

	pure integer function map_string_point_bucket(this, hash) result(bucket)
		class(map_string_point), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function map_string_point_find_slot(this, key, hash) result(slot)
		class(map_string_point), intent(in) :: this
		character(*), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket
		integer :: index

		slot = 0

		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return

		bucket = map_string_point_bucket(this, hash)
		index = this%buckets(bucket)

		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (map_string_point_key_equal( &
						this%items(index)%pair%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function map_string_point_contains(this, key)
		class(map_string_point), intent(in) :: this
		character(*), intent(in) :: key
!private
		integer(i8) :: hash

		hash = map_string_point_hash(key)

		map_string_point_contains = &
			map_string_point_find_slot(this, key, hash) /= 0
	end function

	subroutine map_string_point_add(this, key, value)
		class(map_string_point), intent(inout) :: this
		character(*), intent(in) :: key
		type(point), intent(in) :: value
!private
		integer(i8) :: bucket, hash, slot

		hash = map_string_point_hash(key)
		slot = map_string_point_find_slot(this, key, hash)

		if (slot /= 0) then

			this%items(slot)%pair%value = value

			return
		end if

		if (.not. allocated(this%items)) then
			call map_string_point_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call map_string_point_grow(this)
		end if

		slot = map_string_point_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		allocate(this%items(slot)%pair%key, source=key)

		this%items(slot)%pair%value = value

		bucket = map_string_point_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function map_string_point_free_slot(this) result(slot)
		class(map_string_point), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do

		call map_string_point_grow(this)

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "map: no free slot"
	end function

	function map_string_point_find(this, key) result(value)
		class(map_string_point), target, intent(in) :: this
		character(*), intent(in) :: key
		type(point), pointer :: value
!private
		integer(i8) :: hash, slot

		nullify(value)
		hash = map_string_point_hash(key)
		slot = map_string_point_find_slot(this, key, hash)
		if (slot == 0) return

		value => this%items(slot)%pair%value

	end function

	function map_string_point_get(this, key) result(value)
		class(map_string_point), intent(in) :: this
		character(*), intent(in) :: key
		type(point), allocatable :: value
!private
		integer(i8) :: hash, slot

		hash = map_string_point_hash(key)
		slot = map_string_point_find_slot(this, key, hash)
		if (slot == 0) return

		value = this%items(slot)%pair%value

	end function

	subroutine map_string_point_remove(this, key)
		class(map_string_point), intent(inout) :: this
		character(*), intent(in) :: key

		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = map_string_point_hash(key)
		if (this%bucket_count == 0) return
		bucket = map_string_point_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (map_string_point_key_equal( &
						this%items(index)%pair%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call map_string_point_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine map_string_point_release(this, slot)
		class(map_string_point), intent(inout) :: this
		integer, intent(in) :: slot

		if (allocated(this%items(slot)%pair%key)) then
			deallocate(this%items(slot)%pair%key)
		end if

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine map_string_point_clear(this)
		class(map_string_point), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call map_string_point_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function map_string_point_size(this)
		class(map_string_point), intent(in) :: this

		map_string_point_size = this%used
	end function

	pure logical function map_string_point_is_empty(this)
		class(map_string_point), intent(in) :: this

		map_string_point_is_empty = this%used == 0
	end function

	pure integer function map_string_point_capacity(this)
		class(map_string_point), intent(in) :: this

		if (allocated(this%items)) then
			map_string_point_capacity = size(this%items)
		else
			map_string_point_capacity = 0
		end if
	end function

	subroutine map_string_point_allocate(this, capacity)
		class(map_string_point), intent(inout) :: this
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

	subroutine map_string_point_grow(this)
		class(map_string_point), intent(inout) :: this

		type(map_string_point_item), allocatable :: old(:)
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

			call map_string_point_move_pair(this%items(i)%pair, old(i)%pair)

			bucket = map_string_point_bucket(this, this%items(i)%hash)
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

	subroutine map_string_point_move_pair(lhs, rhs)
		type(map_string_point_pair), intent(inout) :: lhs
		type(map_string_point_pair), intent(inout) :: rhs

		call move_alloc(rhs%key, lhs%key)

		lhs%value = rhs%value

	end subroutine

	function map_string_point_get_iterator(this) result(it)
		class(map_string_point), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(map_string_point_iterator :: it)
		select type(it)
		type is (map_string_point_iterator)
			it%map => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function map_string_point_iterator_move_next(this)
		class(map_string_point_iterator), target, intent(inout) :: this
!private
		map_string_point_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%map)) return
		do while (this%index <= size(this%map%items))
			if (this%map%items(this%index)%occupied) then
				this%current => this%map%items(this%index)%pair
				this%index = this%index + 1
				map_string_point_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine map_string_point_iterator_reset(this)
		class(map_string_point_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine map_string_point_iterator_assign(lhs, rhs)
		class(map_string_point_iterator), intent(out) :: lhs
		type(map_string_point_iterator), intent(in) :: rhs

		lhs%map => rhs%map
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine map_string_point_iterator_finalize(this)
		type(map_string_point_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%map)
	end subroutine

	subroutine map_string_point_finalize(this)
		type(map_string_point), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call map_string_point_release(this, i)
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

module collections_map_tag_int32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable
	use collections_common, only: function_selector

	use collections_object, only : object_hash => hash

	use test_custom_tag, only: tag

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

	type, public :: map_tag_int32_pair
		type(tag) :: key
		integer(i4) :: value
	end type

	type, private :: map_tag_int32_item
		type(map_tag_int32_pair) :: pair
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: map_tag_int32_iterator
	private
		class(map_tag_int32), pointer :: map => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => map_tag_int32_iterator_move_next
		procedure, pass(this), public :: reset => map_tag_int32_iterator_reset
		procedure, pass(lhs), private :: assign => map_tag_int32_iterator_assign
		generic :: assignment(=) => assign
		final :: map_tag_int32_iterator_finalize
	end type

	type, extends(iterable), public :: map_tag_int32
	private
		type(map_tag_int32_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => map_tag_int32_add
		procedure, pass(this), public :: remove => map_tag_int32_remove
		procedure, pass(this), public :: contains => map_tag_int32_contains
		procedure, pass(this), public :: find => map_tag_int32_find
		procedure, pass(this), public :: get => map_tag_int32_get
		procedure, pass(this), public :: clear => map_tag_int32_clear
		procedure, pass(this), public :: size => map_tag_int32_size
		procedure, pass(this), public :: is_empty => map_tag_int32_is_empty
		procedure, pass(this), public :: capacity => map_tag_int32_capacity
		procedure, pass(this), public :: get_iterator => map_tag_int32_get_iterator
		final :: map_tag_int32_finalize
	end type

	interface add
		module procedure :: map_tag_int32_add
	end interface

	interface remove
		module procedure :: map_tag_int32_remove
	end interface

	interface contains
		module procedure :: map_tag_int32_contains
	end interface

	interface find
		module procedure :: map_tag_int32_find
	end interface

	interface get
		module procedure :: map_tag_int32_get
	end interface

	interface clear
		module procedure :: map_tag_int32_clear
	end interface

	interface size
		module procedure :: map_tag_int32_size
	end interface

	interface is_empty
		module procedure :: map_tag_int32_is_empty
	end interface

	interface capacity
		module procedure :: map_tag_int32_capacity
	end interface

	interface get_iterator
		module procedure :: map_tag_int32_get_iterator
	end interface

	interface map_tag_int32
		module procedure :: map_tag_int32_from_array
		module procedure :: map_tag_int32_from_iterable
		module procedure :: map_tag_int32_from_array_selector
		module procedure :: map_tag_int32_from_iterable_selector
	end interface

contains

	function map_tag_int32_from_array(values) result(this)
    	type(map_tag_int32) :: this
		type(map_tag_int32_pair), intent(in) :: values(:)

		integer :: i

		do i = 1, size(values)
			call this%add(values(i)%key, values(i)%value)
		end do
	end function

	function map_tag_int32_from_iterable(source) result(this)
		type(map_tag_int32) :: this
		class(iterable), intent(in) :: source

		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())
			select type (pair => it%current)
			type is (map_tag_int32_pair)
				call this%add(pair%key, pair%value)
			class default
				error stop "map: iterable element is not a key-value pair"
			end select
		end do
	end function

	function map_tag_int32_from_array_selector(values, f) result(this)
		type(map_tag_int32) :: this
		integer(i4), intent(in) :: values(:)
		procedure(function_selector) :: f
!private
		integer :: i

		do i = 1, size(values)
			select type (key => f(values(i)))

			type is (tag)

				call this%add(key, values(i))

			class default

				error stop "map: key element is not compatible"

			end select
		end do
	end function

	function map_tag_int32_from_iterable_selector(source, f) result(this)
		type(map_tag_int32) :: this
		class(iterable), intent(in) :: source
		procedure(function_selector) :: f
!private
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())
			select type (key => f(it%current))

			type is (tag)

				select type (value => it%current)

				type is (integer(i4))

					call this%add(key, value)
				end select

			class default

					error stop "map: key element is not compatible"

			end select
		end do
	end function

	function map_tag_int32_hash(key) result(hash)
		type(tag), intent(in) :: key
		integer(i8) :: hash
!private

		hash = object_hash(key)

	end function

	logical function map_tag_int32_key_equal(lhs, rhs) result(equal)
		type(tag), intent(in) :: lhs
		type(tag), intent(in) :: rhs

    equal = lhs == rhs

	end function

	pure integer function map_tag_int32_bucket(this, hash) result(bucket)
		class(map_tag_int32), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function map_tag_int32_find_slot(this, key, hash) result(slot)
		class(map_tag_int32), intent(in) :: this
		type(tag), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket
		integer :: index

		slot = 0

		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return

		bucket = map_tag_int32_bucket(this, hash)
		index = this%buckets(bucket)

		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (map_tag_int32_key_equal( &
						this%items(index)%pair%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function map_tag_int32_contains(this, key)
		class(map_tag_int32), intent(in) :: this
		type(tag), intent(in) :: key
!private
		integer(i8) :: hash

		hash = map_tag_int32_hash(key)

		map_tag_int32_contains = &
			map_tag_int32_find_slot(this, key, hash) /= 0
	end function

	subroutine map_tag_int32_add(this, key, value)
		class(map_tag_int32), intent(inout) :: this
		type(tag), intent(in) :: key
		integer(i4), intent(in) :: value
!private
		integer(i8) :: bucket, hash, slot

		hash = map_tag_int32_hash(key)
		slot = map_tag_int32_find_slot(this, key, hash)

		if (slot /= 0) then

			this%items(slot)%pair%value = value

			return
		end if

		if (.not. allocated(this%items)) then
			call map_tag_int32_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call map_tag_int32_grow(this)
		end if

		slot = map_tag_int32_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%pair%key = key

		this%items(slot)%pair%value = value

		bucket = map_tag_int32_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function map_tag_int32_free_slot(this) result(slot)
		class(map_tag_int32), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do

		call map_tag_int32_grow(this)

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "map: no free slot"
	end function

	function map_tag_int32_find(this, key) result(value)
		class(map_tag_int32), target, intent(in) :: this
		type(tag), intent(in) :: key
		integer(i4), pointer :: value
!private
		integer(i8) :: hash, slot

		nullify(value)
		hash = map_tag_int32_hash(key)
		slot = map_tag_int32_find_slot(this, key, hash)
		if (slot == 0) return

		value => this%items(slot)%pair%value

	end function

	function map_tag_int32_get(this, key) result(value)
		class(map_tag_int32), intent(in) :: this
		type(tag), intent(in) :: key
		integer(i4), allocatable :: value
!private
		integer(i8) :: hash, slot

		hash = map_tag_int32_hash(key)
		slot = map_tag_int32_find_slot(this, key, hash)
		if (slot == 0) return

		value = this%items(slot)%pair%value

	end function

	subroutine map_tag_int32_remove(this, key)
		class(map_tag_int32), intent(inout) :: this
		type(tag), intent(in) :: key

		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = map_tag_int32_hash(key)
		if (this%bucket_count == 0) return
		bucket = map_tag_int32_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (map_tag_int32_key_equal( &
						this%items(index)%pair%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call map_tag_int32_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine map_tag_int32_release(this, slot)
		class(map_tag_int32), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine map_tag_int32_clear(this)
		class(map_tag_int32), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call map_tag_int32_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function map_tag_int32_size(this)
		class(map_tag_int32), intent(in) :: this

		map_tag_int32_size = this%used
	end function

	pure logical function map_tag_int32_is_empty(this)
		class(map_tag_int32), intent(in) :: this

		map_tag_int32_is_empty = this%used == 0
	end function

	pure integer function map_tag_int32_capacity(this)
		class(map_tag_int32), intent(in) :: this

		if (allocated(this%items)) then
			map_tag_int32_capacity = size(this%items)
		else
			map_tag_int32_capacity = 0
		end if
	end function

	subroutine map_tag_int32_allocate(this, capacity)
		class(map_tag_int32), intent(inout) :: this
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

	subroutine map_tag_int32_grow(this)
		class(map_tag_int32), intent(inout) :: this

		type(map_tag_int32_item), allocatable :: old(:)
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

			call map_tag_int32_move_pair(this%items(i)%pair, old(i)%pair)

			bucket = map_tag_int32_bucket(this, this%items(i)%hash)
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

	subroutine map_tag_int32_move_pair(lhs, rhs)
		type(map_tag_int32_pair), intent(inout) :: lhs
		type(map_tag_int32_pair), intent(inout) :: rhs

		lhs%key = rhs%key

		lhs%value = rhs%value

	end subroutine

	function map_tag_int32_get_iterator(this) result(it)
		class(map_tag_int32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(map_tag_int32_iterator :: it)
		select type(it)
		type is (map_tag_int32_iterator)
			it%map => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function map_tag_int32_iterator_move_next(this)
		class(map_tag_int32_iterator), target, intent(inout) :: this
!private
		map_tag_int32_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%map)) return
		do while (this%index <= size(this%map%items))
			if (this%map%items(this%index)%occupied) then
				this%current => this%map%items(this%index)%pair
				this%index = this%index + 1
				map_tag_int32_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine map_tag_int32_iterator_reset(this)
		class(map_tag_int32_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine map_tag_int32_iterator_assign(lhs, rhs)
		class(map_tag_int32_iterator), intent(out) :: lhs
		type(map_tag_int32_iterator), intent(in) :: rhs

		lhs%map => rhs%map
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine map_tag_int32_iterator_finalize(this)
		type(map_tag_int32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%map)
	end subroutine

	subroutine map_tag_int32_finalize(this)
		type(map_tag_int32), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call map_tag_int32_release(this, i)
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

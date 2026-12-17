! Generated from include/Queue.t90 by tools/Update-Collections.ps1.
! Do not edit: change the template and regenerate.

module collections_queue_int8
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: queue_int8_iterator
	private
		class(queue_int8), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_int8_iterator_move_next
		procedure, pass(this), public :: reset     => queue_int8_iterator_reset
		procedure, pass(lhs), private :: assign => queue_int8_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_int8_iterator_finalize
	end type

	type, extends(iterable), public :: queue_int8
	private

		integer(i1), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_int8_enqueue
		procedure, pass(this), public :: dequeue     => queue_int8_dequeue
		procedure, pass(this), public :: peek        => queue_int8_peek
		procedure, pass(this), public :: clear       => queue_int8_clear
		procedure, pass(this), public :: size        => queue_int8_size
		procedure, pass(this), public :: is_empty    => queue_int8_is_empty
		procedure, pass(this), public :: capacity    => queue_int8_capacity
		procedure, pass(this), public :: get_iterator => queue_int8_get_iterator
		final :: queue_int8_finalize
	end type

	interface enqueue
		module procedure :: queue_int8_enqueue
	end interface

	interface dequeue
		module procedure :: queue_int8_dequeue
	end interface

	interface peek
		module procedure :: queue_int8_peek
	end interface

	interface clear
		module procedure :: queue_int8_clear
	end interface

	interface size
		module procedure :: queue_int8_size
	end interface

	interface is_empty
		module procedure :: queue_int8_is_empty
	end interface

	interface capacity
		module procedure :: queue_int8_capacity
	end interface

	interface get_iterator
		module procedure :: queue_int8_get_iterator
	end interface

	interface queue_int8
		module procedure :: queue_int8_from_array
		module procedure :: queue_int8_from_iterable
	end interface

contains

	function queue_int8_from_array(values) result(this)

		integer(i1), intent(in) :: values(:)

		type(queue_int8) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_int8_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_int8) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i1))
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_int8_enqueue(this,value)
		class(queue_int8), intent(inout) :: this

		integer(i1), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_int8_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_int8_dequeue(this) result(value)
		class(queue_int8), intent(inout) :: this

		integer(i1) :: value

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

	function queue_int8_peek(this) result(value)
		class(queue_int8), intent(in) :: this

		integer(i1) :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_int8_clear(this)
		class(queue_int8), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_int8_size(this)
		class(queue_int8), intent(in) :: this

		queue_int8_size = this%used
	end function

	pure logical function queue_int8_is_empty(this)
		class(queue_int8), intent(in) :: this

		queue_int8_is_empty = this%used == 0
	end function

	pure integer function queue_int8_capacity(this)
		class(queue_int8), intent(in) :: this

		if (allocated(this%items)) then
			queue_int8_capacity = size(this%items)
		else
			queue_int8_capacity = 0
		end if
	end function

	subroutine queue_int8_grow(this)
		class(queue_int8), intent(inout) :: this
!private

		integer(i1), allocatable :: old(:)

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

	function queue_int8_get_iterator(this) result(it)
		class(queue_int8), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_int8_iterator :: it)
		select type(it)
		type is (queue_int8_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_int8_iterator_move_next(this)
		class(queue_int8_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_int8_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_int8_iterator_move_next = .true.
	end function

	subroutine queue_int8_iterator_reset(this)
		class(queue_int8_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_int8_iterator_assign(lhs,rhs)
		class(queue_int8_iterator), intent(out) :: lhs
		type(queue_int8_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_int8_iterator_finalize(this)
		type(queue_int8_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_int8_finalize(this)
		type(queue_int8), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_queue_int16
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: queue_int16_iterator
	private
		class(queue_int16), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_int16_iterator_move_next
		procedure, pass(this), public :: reset     => queue_int16_iterator_reset
		procedure, pass(lhs), private :: assign => queue_int16_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_int16_iterator_finalize
	end type

	type, extends(iterable), public :: queue_int16
	private

		integer(i2), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_int16_enqueue
		procedure, pass(this), public :: dequeue     => queue_int16_dequeue
		procedure, pass(this), public :: peek        => queue_int16_peek
		procedure, pass(this), public :: clear       => queue_int16_clear
		procedure, pass(this), public :: size        => queue_int16_size
		procedure, pass(this), public :: is_empty    => queue_int16_is_empty
		procedure, pass(this), public :: capacity    => queue_int16_capacity
		procedure, pass(this), public :: get_iterator => queue_int16_get_iterator
		final :: queue_int16_finalize
	end type

	interface enqueue
		module procedure :: queue_int16_enqueue
	end interface

	interface dequeue
		module procedure :: queue_int16_dequeue
	end interface

	interface peek
		module procedure :: queue_int16_peek
	end interface

	interface clear
		module procedure :: queue_int16_clear
	end interface

	interface size
		module procedure :: queue_int16_size
	end interface

	interface is_empty
		module procedure :: queue_int16_is_empty
	end interface

	interface capacity
		module procedure :: queue_int16_capacity
	end interface

	interface get_iterator
		module procedure :: queue_int16_get_iterator
	end interface

	interface queue_int16
		module procedure :: queue_int16_from_array
		module procedure :: queue_int16_from_iterable
	end interface

contains

	function queue_int16_from_array(values) result(this)

		integer(i2), intent(in) :: values(:)

		type(queue_int16) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_int16_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_int16) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i2))
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_int16_enqueue(this,value)
		class(queue_int16), intent(inout) :: this

		integer(i2), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_int16_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_int16_dequeue(this) result(value)
		class(queue_int16), intent(inout) :: this

		integer(i2) :: value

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

	function queue_int16_peek(this) result(value)
		class(queue_int16), intent(in) :: this

		integer(i2) :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_int16_clear(this)
		class(queue_int16), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_int16_size(this)
		class(queue_int16), intent(in) :: this

		queue_int16_size = this%used
	end function

	pure logical function queue_int16_is_empty(this)
		class(queue_int16), intent(in) :: this

		queue_int16_is_empty = this%used == 0
	end function

	pure integer function queue_int16_capacity(this)
		class(queue_int16), intent(in) :: this

		if (allocated(this%items)) then
			queue_int16_capacity = size(this%items)
		else
			queue_int16_capacity = 0
		end if
	end function

	subroutine queue_int16_grow(this)
		class(queue_int16), intent(inout) :: this
!private

		integer(i2), allocatable :: old(:)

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

	function queue_int16_get_iterator(this) result(it)
		class(queue_int16), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_int16_iterator :: it)
		select type(it)
		type is (queue_int16_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_int16_iterator_move_next(this)
		class(queue_int16_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_int16_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_int16_iterator_move_next = .true.
	end function

	subroutine queue_int16_iterator_reset(this)
		class(queue_int16_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_int16_iterator_assign(lhs,rhs)
		class(queue_int16_iterator), intent(out) :: lhs
		type(queue_int16_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_int16_iterator_finalize(this)
		type(queue_int16_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_int16_finalize(this)
		type(queue_int16), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_queue_int32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: queue_int32_iterator
	private
		class(queue_int32), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_int32_iterator_move_next
		procedure, pass(this), public :: reset     => queue_int32_iterator_reset
		procedure, pass(lhs), private :: assign => queue_int32_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_int32_iterator_finalize
	end type

	type, extends(iterable), public :: queue_int32
	private

		integer(i4), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_int32_enqueue
		procedure, pass(this), public :: dequeue     => queue_int32_dequeue
		procedure, pass(this), public :: peek        => queue_int32_peek
		procedure, pass(this), public :: clear       => queue_int32_clear
		procedure, pass(this), public :: size        => queue_int32_size
		procedure, pass(this), public :: is_empty    => queue_int32_is_empty
		procedure, pass(this), public :: capacity    => queue_int32_capacity
		procedure, pass(this), public :: get_iterator => queue_int32_get_iterator
		final :: queue_int32_finalize
	end type

	interface enqueue
		module procedure :: queue_int32_enqueue
	end interface

	interface dequeue
		module procedure :: queue_int32_dequeue
	end interface

	interface peek
		module procedure :: queue_int32_peek
	end interface

	interface clear
		module procedure :: queue_int32_clear
	end interface

	interface size
		module procedure :: queue_int32_size
	end interface

	interface is_empty
		module procedure :: queue_int32_is_empty
	end interface

	interface capacity
		module procedure :: queue_int32_capacity
	end interface

	interface get_iterator
		module procedure :: queue_int32_get_iterator
	end interface

	interface queue_int32
		module procedure :: queue_int32_from_array
		module procedure :: queue_int32_from_iterable
	end interface

contains

	function queue_int32_from_array(values) result(this)

		integer(i4), intent(in) :: values(:)

		type(queue_int32) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_int32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_int32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i4))
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_int32_enqueue(this,value)
		class(queue_int32), intent(inout) :: this

		integer(i4), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_int32_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_int32_dequeue(this) result(value)
		class(queue_int32), intent(inout) :: this

		integer(i4) :: value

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

	function queue_int32_peek(this) result(value)
		class(queue_int32), intent(in) :: this

		integer(i4) :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_int32_clear(this)
		class(queue_int32), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_int32_size(this)
		class(queue_int32), intent(in) :: this

		queue_int32_size = this%used
	end function

	pure logical function queue_int32_is_empty(this)
		class(queue_int32), intent(in) :: this

		queue_int32_is_empty = this%used == 0
	end function

	pure integer function queue_int32_capacity(this)
		class(queue_int32), intent(in) :: this

		if (allocated(this%items)) then
			queue_int32_capacity = size(this%items)
		else
			queue_int32_capacity = 0
		end if
	end function

	subroutine queue_int32_grow(this)
		class(queue_int32), intent(inout) :: this
!private

		integer(i4), allocatable :: old(:)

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

	function queue_int32_get_iterator(this) result(it)
		class(queue_int32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_int32_iterator :: it)
		select type(it)
		type is (queue_int32_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_int32_iterator_move_next(this)
		class(queue_int32_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_int32_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_int32_iterator_move_next = .true.
	end function

	subroutine queue_int32_iterator_reset(this)
		class(queue_int32_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_int32_iterator_assign(lhs,rhs)
		class(queue_int32_iterator), intent(out) :: lhs
		type(queue_int32_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_int32_iterator_finalize(this)
		type(queue_int32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_int32_finalize(this)
		type(queue_int32), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_queue_int64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: queue_int64_iterator
	private
		class(queue_int64), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_int64_iterator_move_next
		procedure, pass(this), public :: reset     => queue_int64_iterator_reset
		procedure, pass(lhs), private :: assign => queue_int64_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_int64_iterator_finalize
	end type

	type, extends(iterable), public :: queue_int64
	private

		integer(i8), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_int64_enqueue
		procedure, pass(this), public :: dequeue     => queue_int64_dequeue
		procedure, pass(this), public :: peek        => queue_int64_peek
		procedure, pass(this), public :: clear       => queue_int64_clear
		procedure, pass(this), public :: size        => queue_int64_size
		procedure, pass(this), public :: is_empty    => queue_int64_is_empty
		procedure, pass(this), public :: capacity    => queue_int64_capacity
		procedure, pass(this), public :: get_iterator => queue_int64_get_iterator
		final :: queue_int64_finalize
	end type

	interface enqueue
		module procedure :: queue_int64_enqueue
	end interface

	interface dequeue
		module procedure :: queue_int64_dequeue
	end interface

	interface peek
		module procedure :: queue_int64_peek
	end interface

	interface clear
		module procedure :: queue_int64_clear
	end interface

	interface size
		module procedure :: queue_int64_size
	end interface

	interface is_empty
		module procedure :: queue_int64_is_empty
	end interface

	interface capacity
		module procedure :: queue_int64_capacity
	end interface

	interface get_iterator
		module procedure :: queue_int64_get_iterator
	end interface

	interface queue_int64
		module procedure :: queue_int64_from_array
		module procedure :: queue_int64_from_iterable
	end interface

contains

	function queue_int64_from_array(values) result(this)

		integer(i8), intent(in) :: values(:)

		type(queue_int64) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_int64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_int64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i8))
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_int64_enqueue(this,value)
		class(queue_int64), intent(inout) :: this

		integer(i8), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_int64_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_int64_dequeue(this) result(value)
		class(queue_int64), intent(inout) :: this

		integer(i8) :: value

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

	function queue_int64_peek(this) result(value)
		class(queue_int64), intent(in) :: this

		integer(i8) :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_int64_clear(this)
		class(queue_int64), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_int64_size(this)
		class(queue_int64), intent(in) :: this

		queue_int64_size = this%used
	end function

	pure logical function queue_int64_is_empty(this)
		class(queue_int64), intent(in) :: this

		queue_int64_is_empty = this%used == 0
	end function

	pure integer function queue_int64_capacity(this)
		class(queue_int64), intent(in) :: this

		if (allocated(this%items)) then
			queue_int64_capacity = size(this%items)
		else
			queue_int64_capacity = 0
		end if
	end function

	subroutine queue_int64_grow(this)
		class(queue_int64), intent(inout) :: this
!private

		integer(i8), allocatable :: old(:)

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

	function queue_int64_get_iterator(this) result(it)
		class(queue_int64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_int64_iterator :: it)
		select type(it)
		type is (queue_int64_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_int64_iterator_move_next(this)
		class(queue_int64_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_int64_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_int64_iterator_move_next = .true.
	end function

	subroutine queue_int64_iterator_reset(this)
		class(queue_int64_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_int64_iterator_assign(lhs,rhs)
		class(queue_int64_iterator), intent(out) :: lhs
		type(queue_int64_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_int64_iterator_finalize(this)
		type(queue_int64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_int64_finalize(this)
		type(queue_int64), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_queue_real32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: queue_real32_iterator
	private
		class(queue_real32), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_real32_iterator_move_next
		procedure, pass(this), public :: reset     => queue_real32_iterator_reset
		procedure, pass(lhs), private :: assign => queue_real32_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_real32_iterator_finalize
	end type

	type, extends(iterable), public :: queue_real32
	private

		real(r4), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_real32_enqueue
		procedure, pass(this), public :: dequeue     => queue_real32_dequeue
		procedure, pass(this), public :: peek        => queue_real32_peek
		procedure, pass(this), public :: clear       => queue_real32_clear
		procedure, pass(this), public :: size        => queue_real32_size
		procedure, pass(this), public :: is_empty    => queue_real32_is_empty
		procedure, pass(this), public :: capacity    => queue_real32_capacity
		procedure, pass(this), public :: get_iterator => queue_real32_get_iterator
		final :: queue_real32_finalize
	end type

	interface enqueue
		module procedure :: queue_real32_enqueue
	end interface

	interface dequeue
		module procedure :: queue_real32_dequeue
	end interface

	interface peek
		module procedure :: queue_real32_peek
	end interface

	interface clear
		module procedure :: queue_real32_clear
	end interface

	interface size
		module procedure :: queue_real32_size
	end interface

	interface is_empty
		module procedure :: queue_real32_is_empty
	end interface

	interface capacity
		module procedure :: queue_real32_capacity
	end interface

	interface get_iterator
		module procedure :: queue_real32_get_iterator
	end interface

	interface queue_real32
		module procedure :: queue_real32_from_array
		module procedure :: queue_real32_from_iterable
	end interface

contains

	function queue_real32_from_array(values) result(this)

		real(r4), intent(in) :: values(:)

		type(queue_real32) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_real32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_real32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r4))
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_real32_enqueue(this,value)
		class(queue_real32), intent(inout) :: this

		real(r4), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_real32_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_real32_dequeue(this) result(value)
		class(queue_real32), intent(inout) :: this

		real(r4) :: value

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

	function queue_real32_peek(this) result(value)
		class(queue_real32), intent(in) :: this

		real(r4) :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_real32_clear(this)
		class(queue_real32), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_real32_size(this)
		class(queue_real32), intent(in) :: this

		queue_real32_size = this%used
	end function

	pure logical function queue_real32_is_empty(this)
		class(queue_real32), intent(in) :: this

		queue_real32_is_empty = this%used == 0
	end function

	pure integer function queue_real32_capacity(this)
		class(queue_real32), intent(in) :: this

		if (allocated(this%items)) then
			queue_real32_capacity = size(this%items)
		else
			queue_real32_capacity = 0
		end if
	end function

	subroutine queue_real32_grow(this)
		class(queue_real32), intent(inout) :: this
!private

		real(r4), allocatable :: old(:)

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

	function queue_real32_get_iterator(this) result(it)
		class(queue_real32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_real32_iterator :: it)
		select type(it)
		type is (queue_real32_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_real32_iterator_move_next(this)
		class(queue_real32_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_real32_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_real32_iterator_move_next = .true.
	end function

	subroutine queue_real32_iterator_reset(this)
		class(queue_real32_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_real32_iterator_assign(lhs,rhs)
		class(queue_real32_iterator), intent(out) :: lhs
		type(queue_real32_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_real32_iterator_finalize(this)
		type(queue_real32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_real32_finalize(this)
		type(queue_real32), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_queue_real64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: queue_real64_iterator
	private
		class(queue_real64), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_real64_iterator_move_next
		procedure, pass(this), public :: reset     => queue_real64_iterator_reset
		procedure, pass(lhs), private :: assign => queue_real64_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_real64_iterator_finalize
	end type

	type, extends(iterable), public :: queue_real64
	private

		real(r8), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_real64_enqueue
		procedure, pass(this), public :: dequeue     => queue_real64_dequeue
		procedure, pass(this), public :: peek        => queue_real64_peek
		procedure, pass(this), public :: clear       => queue_real64_clear
		procedure, pass(this), public :: size        => queue_real64_size
		procedure, pass(this), public :: is_empty    => queue_real64_is_empty
		procedure, pass(this), public :: capacity    => queue_real64_capacity
		procedure, pass(this), public :: get_iterator => queue_real64_get_iterator
		final :: queue_real64_finalize
	end type

	interface enqueue
		module procedure :: queue_real64_enqueue
	end interface

	interface dequeue
		module procedure :: queue_real64_dequeue
	end interface

	interface peek
		module procedure :: queue_real64_peek
	end interface

	interface clear
		module procedure :: queue_real64_clear
	end interface

	interface size
		module procedure :: queue_real64_size
	end interface

	interface is_empty
		module procedure :: queue_real64_is_empty
	end interface

	interface capacity
		module procedure :: queue_real64_capacity
	end interface

	interface get_iterator
		module procedure :: queue_real64_get_iterator
	end interface

	interface queue_real64
		module procedure :: queue_real64_from_array
		module procedure :: queue_real64_from_iterable
	end interface

contains

	function queue_real64_from_array(values) result(this)

		real(r8), intent(in) :: values(:)

		type(queue_real64) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_real64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_real64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r8))
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_real64_enqueue(this,value)
		class(queue_real64), intent(inout) :: this

		real(r8), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_real64_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_real64_dequeue(this) result(value)
		class(queue_real64), intent(inout) :: this

		real(r8) :: value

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

	function queue_real64_peek(this) result(value)
		class(queue_real64), intent(in) :: this

		real(r8) :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_real64_clear(this)
		class(queue_real64), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_real64_size(this)
		class(queue_real64), intent(in) :: this

		queue_real64_size = this%used
	end function

	pure logical function queue_real64_is_empty(this)
		class(queue_real64), intent(in) :: this

		queue_real64_is_empty = this%used == 0
	end function

	pure integer function queue_real64_capacity(this)
		class(queue_real64), intent(in) :: this

		if (allocated(this%items)) then
			queue_real64_capacity = size(this%items)
		else
			queue_real64_capacity = 0
		end if
	end function

	subroutine queue_real64_grow(this)
		class(queue_real64), intent(inout) :: this
!private

		real(r8), allocatable :: old(:)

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

	function queue_real64_get_iterator(this) result(it)
		class(queue_real64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_real64_iterator :: it)
		select type(it)
		type is (queue_real64_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_real64_iterator_move_next(this)
		class(queue_real64_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_real64_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_real64_iterator_move_next = .true.
	end function

	subroutine queue_real64_iterator_reset(this)
		class(queue_real64_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_real64_iterator_assign(lhs,rhs)
		class(queue_real64_iterator), intent(out) :: lhs
		type(queue_real64_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_real64_iterator_finalize(this)
		type(queue_real64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_real64_finalize(this)
		type(queue_real64), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

#ifdef _R16

module collections_queue_real128
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: queue_real128_iterator
	private
		class(queue_real128), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_real128_iterator_move_next
		procedure, pass(this), public :: reset     => queue_real128_iterator_reset
		procedure, pass(lhs), private :: assign => queue_real128_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_real128_iterator_finalize
	end type

	type, extends(iterable), public :: queue_real128
	private

		real(r16), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_real128_enqueue
		procedure, pass(this), public :: dequeue     => queue_real128_dequeue
		procedure, pass(this), public :: peek        => queue_real128_peek
		procedure, pass(this), public :: clear       => queue_real128_clear
		procedure, pass(this), public :: size        => queue_real128_size
		procedure, pass(this), public :: is_empty    => queue_real128_is_empty
		procedure, pass(this), public :: capacity    => queue_real128_capacity
		procedure, pass(this), public :: get_iterator => queue_real128_get_iterator
		final :: queue_real128_finalize
	end type

	interface enqueue
		module procedure :: queue_real128_enqueue
	end interface

	interface dequeue
		module procedure :: queue_real128_dequeue
	end interface

	interface peek
		module procedure :: queue_real128_peek
	end interface

	interface clear
		module procedure :: queue_real128_clear
	end interface

	interface size
		module procedure :: queue_real128_size
	end interface

	interface is_empty
		module procedure :: queue_real128_is_empty
	end interface

	interface capacity
		module procedure :: queue_real128_capacity
	end interface

	interface get_iterator
		module procedure :: queue_real128_get_iterator
	end interface

	interface queue_real128
		module procedure :: queue_real128_from_array
		module procedure :: queue_real128_from_iterable
	end interface

contains

	function queue_real128_from_array(values) result(this)

		real(r16), intent(in) :: values(:)

		type(queue_real128) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_real128_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_real128) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r16))
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_real128_enqueue(this,value)
		class(queue_real128), intent(inout) :: this

		real(r16), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_real128_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_real128_dequeue(this) result(value)
		class(queue_real128), intent(inout) :: this

		real(r16) :: value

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

	function queue_real128_peek(this) result(value)
		class(queue_real128), intent(in) :: this

		real(r16) :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_real128_clear(this)
		class(queue_real128), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_real128_size(this)
		class(queue_real128), intent(in) :: this

		queue_real128_size = this%used
	end function

	pure logical function queue_real128_is_empty(this)
		class(queue_real128), intent(in) :: this

		queue_real128_is_empty = this%used == 0
	end function

	pure integer function queue_real128_capacity(this)
		class(queue_real128), intent(in) :: this

		if (allocated(this%items)) then
			queue_real128_capacity = size(this%items)
		else
			queue_real128_capacity = 0
		end if
	end function

	subroutine queue_real128_grow(this)
		class(queue_real128), intent(inout) :: this
!private

		real(r16), allocatable :: old(:)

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

	function queue_real128_get_iterator(this) result(it)
		class(queue_real128), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_real128_iterator :: it)
		select type(it)
		type is (queue_real128_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_real128_iterator_move_next(this)
		class(queue_real128_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_real128_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_real128_iterator_move_next = .true.
	end function

	subroutine queue_real128_iterator_reset(this)
		class(queue_real128_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_real128_iterator_assign(lhs,rhs)
		class(queue_real128_iterator), intent(out) :: lhs
		type(queue_real128_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_real128_iterator_finalize(this)
		type(queue_real128_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_real128_finalize(this)
		type(queue_real128), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

#endif

module collections_queue_complex32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: queue_complex32_iterator
	private
		class(queue_complex32), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_complex32_iterator_move_next
		procedure, pass(this), public :: reset     => queue_complex32_iterator_reset
		procedure, pass(lhs), private :: assign => queue_complex32_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_complex32_iterator_finalize
	end type

	type, extends(iterable), public :: queue_complex32
	private

		complex(r4), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_complex32_enqueue
		procedure, pass(this), public :: dequeue     => queue_complex32_dequeue
		procedure, pass(this), public :: peek        => queue_complex32_peek
		procedure, pass(this), public :: clear       => queue_complex32_clear
		procedure, pass(this), public :: size        => queue_complex32_size
		procedure, pass(this), public :: is_empty    => queue_complex32_is_empty
		procedure, pass(this), public :: capacity    => queue_complex32_capacity
		procedure, pass(this), public :: get_iterator => queue_complex32_get_iterator
		final :: queue_complex32_finalize
	end type

	interface enqueue
		module procedure :: queue_complex32_enqueue
	end interface

	interface dequeue
		module procedure :: queue_complex32_dequeue
	end interface

	interface peek
		module procedure :: queue_complex32_peek
	end interface

	interface clear
		module procedure :: queue_complex32_clear
	end interface

	interface size
		module procedure :: queue_complex32_size
	end interface

	interface is_empty
		module procedure :: queue_complex32_is_empty
	end interface

	interface capacity
		module procedure :: queue_complex32_capacity
	end interface

	interface get_iterator
		module procedure :: queue_complex32_get_iterator
	end interface

	interface queue_complex32
		module procedure :: queue_complex32_from_array
		module procedure :: queue_complex32_from_iterable
	end interface

contains

	function queue_complex32_from_array(values) result(this)

		complex(r4), intent(in) :: values(:)

		type(queue_complex32) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_complex32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_complex32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r4))
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_complex32_enqueue(this,value)
		class(queue_complex32), intent(inout) :: this

		complex(r4), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_complex32_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_complex32_dequeue(this) result(value)
		class(queue_complex32), intent(inout) :: this

		complex(r4) :: value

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

	function queue_complex32_peek(this) result(value)
		class(queue_complex32), intent(in) :: this

		complex(r4) :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_complex32_clear(this)
		class(queue_complex32), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_complex32_size(this)
		class(queue_complex32), intent(in) :: this

		queue_complex32_size = this%used
	end function

	pure logical function queue_complex32_is_empty(this)
		class(queue_complex32), intent(in) :: this

		queue_complex32_is_empty = this%used == 0
	end function

	pure integer function queue_complex32_capacity(this)
		class(queue_complex32), intent(in) :: this

		if (allocated(this%items)) then
			queue_complex32_capacity = size(this%items)
		else
			queue_complex32_capacity = 0
		end if
	end function

	subroutine queue_complex32_grow(this)
		class(queue_complex32), intent(inout) :: this
!private

		complex(r4), allocatable :: old(:)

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

	function queue_complex32_get_iterator(this) result(it)
		class(queue_complex32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_complex32_iterator :: it)
		select type(it)
		type is (queue_complex32_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_complex32_iterator_move_next(this)
		class(queue_complex32_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_complex32_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_complex32_iterator_move_next = .true.
	end function

	subroutine queue_complex32_iterator_reset(this)
		class(queue_complex32_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_complex32_iterator_assign(lhs,rhs)
		class(queue_complex32_iterator), intent(out) :: lhs
		type(queue_complex32_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_complex32_iterator_finalize(this)
		type(queue_complex32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_complex32_finalize(this)
		type(queue_complex32), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_queue_complex64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: queue_complex64_iterator
	private
		class(queue_complex64), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_complex64_iterator_move_next
		procedure, pass(this), public :: reset     => queue_complex64_iterator_reset
		procedure, pass(lhs), private :: assign => queue_complex64_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_complex64_iterator_finalize
	end type

	type, extends(iterable), public :: queue_complex64
	private

		complex(r8), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_complex64_enqueue
		procedure, pass(this), public :: dequeue     => queue_complex64_dequeue
		procedure, pass(this), public :: peek        => queue_complex64_peek
		procedure, pass(this), public :: clear       => queue_complex64_clear
		procedure, pass(this), public :: size        => queue_complex64_size
		procedure, pass(this), public :: is_empty    => queue_complex64_is_empty
		procedure, pass(this), public :: capacity    => queue_complex64_capacity
		procedure, pass(this), public :: get_iterator => queue_complex64_get_iterator
		final :: queue_complex64_finalize
	end type

	interface enqueue
		module procedure :: queue_complex64_enqueue
	end interface

	interface dequeue
		module procedure :: queue_complex64_dequeue
	end interface

	interface peek
		module procedure :: queue_complex64_peek
	end interface

	interface clear
		module procedure :: queue_complex64_clear
	end interface

	interface size
		module procedure :: queue_complex64_size
	end interface

	interface is_empty
		module procedure :: queue_complex64_is_empty
	end interface

	interface capacity
		module procedure :: queue_complex64_capacity
	end interface

	interface get_iterator
		module procedure :: queue_complex64_get_iterator
	end interface

	interface queue_complex64
		module procedure :: queue_complex64_from_array
		module procedure :: queue_complex64_from_iterable
	end interface

contains

	function queue_complex64_from_array(values) result(this)

		complex(r8), intent(in) :: values(:)

		type(queue_complex64) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_complex64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_complex64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r8))
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_complex64_enqueue(this,value)
		class(queue_complex64), intent(inout) :: this

		complex(r8), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_complex64_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_complex64_dequeue(this) result(value)
		class(queue_complex64), intent(inout) :: this

		complex(r8) :: value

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

	function queue_complex64_peek(this) result(value)
		class(queue_complex64), intent(in) :: this

		complex(r8) :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_complex64_clear(this)
		class(queue_complex64), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_complex64_size(this)
		class(queue_complex64), intent(in) :: this

		queue_complex64_size = this%used
	end function

	pure logical function queue_complex64_is_empty(this)
		class(queue_complex64), intent(in) :: this

		queue_complex64_is_empty = this%used == 0
	end function

	pure integer function queue_complex64_capacity(this)
		class(queue_complex64), intent(in) :: this

		if (allocated(this%items)) then
			queue_complex64_capacity = size(this%items)
		else
			queue_complex64_capacity = 0
		end if
	end function

	subroutine queue_complex64_grow(this)
		class(queue_complex64), intent(inout) :: this
!private

		complex(r8), allocatable :: old(:)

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

	function queue_complex64_get_iterator(this) result(it)
		class(queue_complex64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_complex64_iterator :: it)
		select type(it)
		type is (queue_complex64_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_complex64_iterator_move_next(this)
		class(queue_complex64_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_complex64_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_complex64_iterator_move_next = .true.
	end function

	subroutine queue_complex64_iterator_reset(this)
		class(queue_complex64_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_complex64_iterator_assign(lhs,rhs)
		class(queue_complex64_iterator), intent(out) :: lhs
		type(queue_complex64_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_complex64_iterator_finalize(this)
		type(queue_complex64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_complex64_finalize(this)
		type(queue_complex64), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

#ifdef _R16

module collections_queue_complex128
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: queue_complex128_iterator
	private
		class(queue_complex128), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_complex128_iterator_move_next
		procedure, pass(this), public :: reset     => queue_complex128_iterator_reset
		procedure, pass(lhs), private :: assign => queue_complex128_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_complex128_iterator_finalize
	end type

	type, extends(iterable), public :: queue_complex128
	private

		complex(r16), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_complex128_enqueue
		procedure, pass(this), public :: dequeue     => queue_complex128_dequeue
		procedure, pass(this), public :: peek        => queue_complex128_peek
		procedure, pass(this), public :: clear       => queue_complex128_clear
		procedure, pass(this), public :: size        => queue_complex128_size
		procedure, pass(this), public :: is_empty    => queue_complex128_is_empty
		procedure, pass(this), public :: capacity    => queue_complex128_capacity
		procedure, pass(this), public :: get_iterator => queue_complex128_get_iterator
		final :: queue_complex128_finalize
	end type

	interface enqueue
		module procedure :: queue_complex128_enqueue
	end interface

	interface dequeue
		module procedure :: queue_complex128_dequeue
	end interface

	interface peek
		module procedure :: queue_complex128_peek
	end interface

	interface clear
		module procedure :: queue_complex128_clear
	end interface

	interface size
		module procedure :: queue_complex128_size
	end interface

	interface is_empty
		module procedure :: queue_complex128_is_empty
	end interface

	interface capacity
		module procedure :: queue_complex128_capacity
	end interface

	interface get_iterator
		module procedure :: queue_complex128_get_iterator
	end interface

	interface queue_complex128
		module procedure :: queue_complex128_from_array
		module procedure :: queue_complex128_from_iterable
	end interface

contains

	function queue_complex128_from_array(values) result(this)

		complex(r16), intent(in) :: values(:)

		type(queue_complex128) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_complex128_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_complex128) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r16))
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_complex128_enqueue(this,value)
		class(queue_complex128), intent(inout) :: this

		complex(r16), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_complex128_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_complex128_dequeue(this) result(value)
		class(queue_complex128), intent(inout) :: this

		complex(r16) :: value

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

	function queue_complex128_peek(this) result(value)
		class(queue_complex128), intent(in) :: this

		complex(r16) :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_complex128_clear(this)
		class(queue_complex128), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_complex128_size(this)
		class(queue_complex128), intent(in) :: this

		queue_complex128_size = this%used
	end function

	pure logical function queue_complex128_is_empty(this)
		class(queue_complex128), intent(in) :: this

		queue_complex128_is_empty = this%used == 0
	end function

	pure integer function queue_complex128_capacity(this)
		class(queue_complex128), intent(in) :: this

		if (allocated(this%items)) then
			queue_complex128_capacity = size(this%items)
		else
			queue_complex128_capacity = 0
		end if
	end function

	subroutine queue_complex128_grow(this)
		class(queue_complex128), intent(inout) :: this
!private

		complex(r16), allocatable :: old(:)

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

	function queue_complex128_get_iterator(this) result(it)
		class(queue_complex128), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_complex128_iterator :: it)
		select type(it)
		type is (queue_complex128_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_complex128_iterator_move_next(this)
		class(queue_complex128_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_complex128_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_complex128_iterator_move_next = .true.
	end function

	subroutine queue_complex128_iterator_reset(this)
		class(queue_complex128_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_complex128_iterator_assign(lhs,rhs)
		class(queue_complex128_iterator), intent(out) :: lhs
		type(queue_complex128_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_complex128_iterator_finalize(this)
		type(queue_complex128_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_complex128_finalize(this)
		type(queue_complex128), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

#endif

module collections_queue_logical
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: queue_logical_iterator
	private
		class(queue_logical), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_logical_iterator_move_next
		procedure, pass(this), public :: reset     => queue_logical_iterator_reset
		procedure, pass(lhs), private :: assign => queue_logical_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_logical_iterator_finalize
	end type

	type, extends(iterable), public :: queue_logical
	private

		logical, allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_logical_enqueue
		procedure, pass(this), public :: dequeue     => queue_logical_dequeue
		procedure, pass(this), public :: peek        => queue_logical_peek
		procedure, pass(this), public :: clear       => queue_logical_clear
		procedure, pass(this), public :: size        => queue_logical_size
		procedure, pass(this), public :: is_empty    => queue_logical_is_empty
		procedure, pass(this), public :: capacity    => queue_logical_capacity
		procedure, pass(this), public :: get_iterator => queue_logical_get_iterator
		final :: queue_logical_finalize
	end type

	interface enqueue
		module procedure :: queue_logical_enqueue
	end interface

	interface dequeue
		module procedure :: queue_logical_dequeue
	end interface

	interface peek
		module procedure :: queue_logical_peek
	end interface

	interface clear
		module procedure :: queue_logical_clear
	end interface

	interface size
		module procedure :: queue_logical_size
	end interface

	interface is_empty
		module procedure :: queue_logical_is_empty
	end interface

	interface capacity
		module procedure :: queue_logical_capacity
	end interface

	interface get_iterator
		module procedure :: queue_logical_get_iterator
	end interface

	interface queue_logical
		module procedure :: queue_logical_from_array
		module procedure :: queue_logical_from_iterable
	end interface

contains

	function queue_logical_from_array(values) result(this)

		logical, intent(in) :: values(:)

		type(queue_logical) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_logical_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_logical) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (logical)
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_logical_enqueue(this,value)
		class(queue_logical), intent(inout) :: this

		logical, intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_logical_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		this%items(position) = value

		this%used = this%used + 1

	end subroutine

	function queue_logical_dequeue(this) result(value)
		class(queue_logical), intent(inout) :: this

		logical :: value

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

	function queue_logical_peek(this) result(value)
		class(queue_logical), intent(in) :: this

		logical :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		value = this%items(this%head)

	end function

	subroutine queue_logical_clear(this)
		class(queue_logical), intent(inout) :: this

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_logical_size(this)
		class(queue_logical), intent(in) :: this

		queue_logical_size = this%used
	end function

	pure logical function queue_logical_is_empty(this)
		class(queue_logical), intent(in) :: this

		queue_logical_is_empty = this%used == 0
	end function

	pure integer function queue_logical_capacity(this)
		class(queue_logical), intent(in) :: this

		if (allocated(this%items)) then
			queue_logical_capacity = size(this%items)
		else
			queue_logical_capacity = 0
		end if
	end function

	subroutine queue_logical_grow(this)
		class(queue_logical), intent(inout) :: this
!private

		logical, allocatable :: old(:)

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

	function queue_logical_get_iterator(this) result(it)
		class(queue_logical), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_logical_iterator :: it)
		select type(it)
		type is (queue_logical_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_logical_iterator_move_next(this)
		class(queue_logical_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_logical_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_logical_iterator_move_next = .true.
	end function

	subroutine queue_logical_iterator_reset(this)
		class(queue_logical_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_logical_iterator_assign(lhs,rhs)
		class(queue_logical_iterator), intent(out) :: lhs
		type(queue_logical_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_logical_iterator_finalize(this)
		type(queue_logical_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_logical_finalize(this)
		type(queue_logical), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_queue_string
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: queue_string_item
		character(:), allocatable :: value
	end type

	type, extends(iterator), public :: queue_string_iterator
	private
		class(queue_string), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_string_iterator_move_next
		procedure, pass(this), public :: reset     => queue_string_iterator_reset
		procedure, pass(lhs), private :: assign => queue_string_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_string_iterator_finalize
	end type

	type, extends(iterable), public :: queue_string
	private

		type(queue_string_item), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_string_enqueue
		procedure, pass(this), public :: dequeue     => queue_string_dequeue
		procedure, pass(this), public :: peek        => queue_string_peek
		procedure, pass(this), public :: clear       => queue_string_clear
		procedure, pass(this), public :: size        => queue_string_size
		procedure, pass(this), public :: is_empty    => queue_string_is_empty
		procedure, pass(this), public :: capacity    => queue_string_capacity
		procedure, pass(this), public :: get_iterator => queue_string_get_iterator
		final :: queue_string_finalize
	end type

	interface enqueue
		module procedure :: queue_string_enqueue
	end interface

	interface dequeue
		module procedure :: queue_string_dequeue
	end interface

	interface peek
		module procedure :: queue_string_peek
	end interface

	interface clear
		module procedure :: queue_string_clear
	end interface

	interface size
		module procedure :: queue_string_size
	end interface

	interface is_empty
		module procedure :: queue_string_is_empty
	end interface

	interface capacity
		module procedure :: queue_string_capacity
	end interface

	interface get_iterator
		module procedure :: queue_string_get_iterator
	end interface

	interface queue_string
		module procedure :: queue_string_from_array
		module procedure :: queue_string_from_iterable
	end interface

contains

	function queue_string_from_array(values) result(this)

		character(*), intent(in) :: values(:)

		type(queue_string) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_string_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_string) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (character(*))
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_string_enqueue(this,value)
		class(queue_string), intent(inout) :: this

		character(*), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_string_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		allocate(this%items(position)%value, source=value)

		this%used = this%used + 1

	end subroutine

	function queue_string_dequeue(this) result(value)
		class(queue_string), intent(inout) :: this

		character(:), allocatable :: value

!private
		integer :: capacity

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		call move_alloc(this%items(this%head)%value, value)

		capacity = size(this%items)

		if (this%used == 1) then
			this%head = 1
		else
			this%head = 1 + mod(this%head,capacity)
		end if

		this%used = this%used - 1

	end function

	function queue_string_peek(this) result(value)
		class(queue_string), intent(in) :: this

		character(:), allocatable :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(this%head)%value)
			allocate(value, source=item)
		end associate

	end function

	subroutine queue_string_clear(this)
		class(queue_string), intent(inout) :: this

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

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_string_size(this)
		class(queue_string), intent(in) :: this

		queue_string_size = this%used
	end function

	pure logical function queue_string_is_empty(this)
		class(queue_string), intent(in) :: this

		queue_string_is_empty = this%used == 0
	end function

	pure integer function queue_string_capacity(this)
		class(queue_string), intent(in) :: this

		if (allocated(this%items)) then
			queue_string_capacity = size(this%items)
		else
			queue_string_capacity = 0
		end if
	end function

	subroutine queue_string_grow(this)
		class(queue_string), intent(inout) :: this
!private

		type(queue_string_item), allocatable :: old(:)

		integer :: i, position, new_capacity, old_capacity

		call move_alloc(this%items,old)

		old_capacity = size(old)
		new_capacity = max(8,2*old_capacity)

		allocate(this%items(new_capacity))

		do i = 1,this%used
			position = 1 + mod(this%head - 1 + i - 1,old_capacity)

			call move_alloc(old(position)%value, this%items(i)%value)

		end do

		this%head = 1

	end subroutine

	function queue_string_get_iterator(this) result(it)
		class(queue_string), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_string_iterator :: it)
		select type(it)
		type is (queue_string_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_string_iterator_move_next(this)
		class(queue_string_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_string_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)%value

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_string_iterator_move_next = .true.
	end function

	subroutine queue_string_iterator_reset(this)
		class(queue_string_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_string_iterator_assign(lhs,rhs)
		class(queue_string_iterator), intent(out) :: lhs
		type(queue_string_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_string_iterator_finalize(this)
		type(queue_string_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_string_finalize(this)
		type(queue_string), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_queue_equatable
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: queue_equatable_item
		class(equatable), allocatable :: value
	end type

	type, extends(iterator), public :: queue_equatable_iterator
	private
		class(queue_equatable), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_equatable_iterator_move_next
		procedure, pass(this), public :: reset     => queue_equatable_iterator_reset
		procedure, pass(lhs), private :: assign => queue_equatable_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_equatable_iterator_finalize
	end type

	type, extends(iterable), public :: queue_equatable
	private

		type(queue_equatable_item), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_equatable_enqueue
		procedure, pass(this), public :: dequeue     => queue_equatable_dequeue
		procedure, pass(this), public :: peek        => queue_equatable_peek
		procedure, pass(this), public :: clear       => queue_equatable_clear
		procedure, pass(this), public :: size        => queue_equatable_size
		procedure, pass(this), public :: is_empty    => queue_equatable_is_empty
		procedure, pass(this), public :: capacity    => queue_equatable_capacity
		procedure, pass(this), public :: get_iterator => queue_equatable_get_iterator
		final :: queue_equatable_finalize
	end type

	interface enqueue
		module procedure :: queue_equatable_enqueue
	end interface

	interface dequeue
		module procedure :: queue_equatable_dequeue
	end interface

	interface peek
		module procedure :: queue_equatable_peek
	end interface

	interface clear
		module procedure :: queue_equatable_clear
	end interface

	interface size
		module procedure :: queue_equatable_size
	end interface

	interface is_empty
		module procedure :: queue_equatable_is_empty
	end interface

	interface capacity
		module procedure :: queue_equatable_capacity
	end interface

	interface get_iterator
		module procedure :: queue_equatable_get_iterator
	end interface

	interface queue_equatable
		module procedure :: queue_equatable_from_array
		module procedure :: queue_equatable_from_iterable
	end interface

contains

	function queue_equatable_from_array(values) result(this)

		class(equatable), intent(in) :: values(:)

		type(queue_equatable) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_equatable_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_equatable) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			class is (equatable)
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_equatable_enqueue(this,value)
		class(queue_equatable), intent(inout) :: this

		class(equatable), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_equatable_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		allocate(this%items(position)%value, source=value)

		this%used = this%used + 1

	end subroutine

	function queue_equatable_dequeue(this) result(value)
		class(queue_equatable), intent(inout) :: this

		class(equatable), allocatable :: value

!private
		integer :: capacity

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		call move_alloc(this%items(this%head)%value, value)

		capacity = size(this%items)

		if (this%used == 1) then
			this%head = 1
		else
			this%head = 1 + mod(this%head,capacity)
		end if

		this%used = this%used - 1

	end function

	function queue_equatable_peek(this) result(value)
		class(queue_equatable), intent(in) :: this

		class(equatable), allocatable :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(this%head)%value)
			allocate(value, source=item)
		end associate

	end function

	subroutine queue_equatable_clear(this)
		class(queue_equatable), intent(inout) :: this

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

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_equatable_size(this)
		class(queue_equatable), intent(in) :: this

		queue_equatable_size = this%used
	end function

	pure logical function queue_equatable_is_empty(this)
		class(queue_equatable), intent(in) :: this

		queue_equatable_is_empty = this%used == 0
	end function

	pure integer function queue_equatable_capacity(this)
		class(queue_equatable), intent(in) :: this

		if (allocated(this%items)) then
			queue_equatable_capacity = size(this%items)
		else
			queue_equatable_capacity = 0
		end if
	end function

	subroutine queue_equatable_grow(this)
		class(queue_equatable), intent(inout) :: this
!private

		type(queue_equatable_item), allocatable :: old(:)

		integer :: i, position, new_capacity, old_capacity

		call move_alloc(this%items,old)

		old_capacity = size(old)
		new_capacity = max(8,2*old_capacity)

		allocate(this%items(new_capacity))

		do i = 1,this%used
			position = 1 + mod(this%head - 1 + i - 1,old_capacity)

			call move_alloc(old(position)%value, this%items(i)%value)

		end do

		this%head = 1

	end subroutine

	function queue_equatable_get_iterator(this) result(it)
		class(queue_equatable), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_equatable_iterator :: it)
		select type(it)
		type is (queue_equatable_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_equatable_iterator_move_next(this)
		class(queue_equatable_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_equatable_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)%value

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_equatable_iterator_move_next = .true.
	end function

	subroutine queue_equatable_iterator_reset(this)
		class(queue_equatable_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_equatable_iterator_assign(lhs,rhs)
		class(queue_equatable_iterator), intent(out) :: lhs
		type(queue_equatable_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_equatable_iterator_finalize(this)
		type(queue_equatable_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_equatable_finalize(this)
		type(queue_equatable), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_queue_object
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: queue_object_item
		class(object), allocatable :: value
	end type

	type, extends(iterator), public :: queue_object_iterator
	private
		class(queue_object), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_object_iterator_move_next
		procedure, pass(this), public :: reset     => queue_object_iterator_reset
		procedure, pass(lhs), private :: assign => queue_object_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_object_iterator_finalize
	end type

	type, extends(iterable), public :: queue_object
	private

		type(queue_object_item), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_object_enqueue
		procedure, pass(this), public :: dequeue     => queue_object_dequeue
		procedure, pass(this), public :: peek        => queue_object_peek
		procedure, pass(this), public :: clear       => queue_object_clear
		procedure, pass(this), public :: size        => queue_object_size
		procedure, pass(this), public :: is_empty    => queue_object_is_empty
		procedure, pass(this), public :: capacity    => queue_object_capacity
		procedure, pass(this), public :: get_iterator => queue_object_get_iterator
		final :: queue_object_finalize
	end type

	interface enqueue
		module procedure :: queue_object_enqueue
	end interface

	interface dequeue
		module procedure :: queue_object_dequeue
	end interface

	interface peek
		module procedure :: queue_object_peek
	end interface

	interface clear
		module procedure :: queue_object_clear
	end interface

	interface size
		module procedure :: queue_object_size
	end interface

	interface is_empty
		module procedure :: queue_object_is_empty
	end interface

	interface capacity
		module procedure :: queue_object_capacity
	end interface

	interface get_iterator
		module procedure :: queue_object_get_iterator
	end interface

	interface queue_object
		module procedure :: queue_object_from_array
		module procedure :: queue_object_from_iterable
	end interface

contains

	function queue_object_from_array(values) result(this)

		class(object), intent(in) :: values(:)

		type(queue_object) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_object_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_object) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			class is (object)
				call this%enqueue(value)
			class default
				error stop "QUEUE_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine queue_object_enqueue(this,value)
		class(queue_object), intent(inout) :: this

		class(object), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_object_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		allocate(this%items(position)%value, source=value)

		this%used = this%used + 1

	end subroutine

	function queue_object_dequeue(this) result(value)
		class(queue_object), intent(inout) :: this

		class(object), allocatable :: value

!private
		integer :: capacity

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

		call move_alloc(this%items(this%head)%value, value)

		capacity = size(this%items)

		if (this%used == 1) then
			this%head = 1
		else
			this%head = 1 + mod(this%head,capacity)
		end if

		this%used = this%used - 1

	end function

	function queue_object_peek(this) result(value)
		class(queue_object), intent(in) :: this

		class(object), allocatable :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(this%head)%value)
			allocate(value, source=item)
		end associate

	end function

	subroutine queue_object_clear(this)
		class(queue_object), intent(inout) :: this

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

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_object_size(this)
		class(queue_object), intent(in) :: this

		queue_object_size = this%used
	end function

	pure logical function queue_object_is_empty(this)
		class(queue_object), intent(in) :: this

		queue_object_is_empty = this%used == 0
	end function

	pure integer function queue_object_capacity(this)
		class(queue_object), intent(in) :: this

		if (allocated(this%items)) then
			queue_object_capacity = size(this%items)
		else
			queue_object_capacity = 0
		end if
	end function

	subroutine queue_object_grow(this)
		class(queue_object), intent(inout) :: this
!private

		type(queue_object_item), allocatable :: old(:)

		integer :: i, position, new_capacity, old_capacity

		call move_alloc(this%items,old)

		old_capacity = size(old)
		new_capacity = max(8,2*old_capacity)

		allocate(this%items(new_capacity))

		do i = 1,this%used
			position = 1 + mod(this%head - 1 + i - 1,old_capacity)

			call move_alloc(old(position)%value, this%items(i)%value)

		end do

		this%head = 1

	end subroutine

	function queue_object_get_iterator(this) result(it)
		class(queue_object), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_object_iterator :: it)
		select type(it)
		type is (queue_object_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_object_iterator_move_next(this)
		class(queue_object_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_object_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)%value

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_object_iterator_move_next = .true.
	end function

	subroutine queue_object_iterator_reset(this)
		class(queue_object_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_object_iterator_assign(lhs,rhs)
		class(queue_object_iterator), intent(out) :: lhs
		type(queue_object_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_object_iterator_finalize(this)
		type(queue_object_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_object_finalize(this)
		type(queue_object), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_queue_any
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: queue_any_item
		class(*), allocatable :: value
	end type

	type, extends(iterator), public :: queue_any_iterator
	private
		class(queue_any), pointer :: queue => null()
		integer :: index = 0
		integer :: count = 0
	contains
		procedure, pass(this), public :: move_next => queue_any_iterator_move_next
		procedure, pass(this), public :: reset     => queue_any_iterator_reset
		procedure, pass(lhs), private :: assign => queue_any_iterator_assign
		generic :: assignment(=) => assign
		final :: queue_any_iterator_finalize
	end type

	type, extends(iterable), public :: queue_any
	private

		type(queue_any_item), allocatable :: items(:)

		integer :: head = 1
		integer :: used = 0
	contains
		procedure, pass(this), public :: enqueue     => queue_any_enqueue
		procedure, pass(this), public :: dequeue     => queue_any_dequeue
		procedure, pass(this), public :: peek        => queue_any_peek
		procedure, pass(this), public :: clear       => queue_any_clear
		procedure, pass(this), public :: size        => queue_any_size
		procedure, pass(this), public :: is_empty    => queue_any_is_empty
		procedure, pass(this), public :: capacity    => queue_any_capacity
		procedure, pass(this), public :: get_iterator => queue_any_get_iterator
		final :: queue_any_finalize
	end type

	interface enqueue
		module procedure :: queue_any_enqueue
	end interface

	interface dequeue
		module procedure :: queue_any_dequeue
	end interface

	interface peek
		module procedure :: queue_any_peek
	end interface

	interface clear
		module procedure :: queue_any_clear
	end interface

	interface size
		module procedure :: queue_any_size
	end interface

	interface is_empty
		module procedure :: queue_any_is_empty
	end interface

	interface capacity
		module procedure :: queue_any_capacity
	end interface

	interface get_iterator
		module procedure :: queue_any_get_iterator
	end interface

	interface queue_any
		module procedure :: queue_any_from_array
		module procedure :: queue_any_from_iterable
	end interface

contains

	function queue_any_from_array(values) result(this)

		class(*), intent(in) :: values(:)

		type(queue_any) :: this
		integer :: i

		do i = 1,size(values)
			call this%enqueue(values(i))
		end do
	end function

	function queue_any_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(queue_any) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			call this%enqueue(it%current)

		end do
	end function

	subroutine queue_any_enqueue(this,value)
		class(queue_any), intent(inout) :: this

		class(*), intent(in) :: value

!private
		integer :: capacity
		integer :: position

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
			this%head = 1
		else if (this%used == size(this%items)) then
			call queue_any_grow(this)
		end if

		capacity = size(this%items)
		position = 1 + mod(this%head - 1 + this%used,capacity)

		allocate(this%items(position)%value, source=value)

		this%used = this%used + 1

	end subroutine

	function queue_any_dequeue(this) result(value)
		class(queue_any), intent(inout) :: this

		class(*), allocatable :: value

!private
		integer :: capacity

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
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

		if (this%used == 1) then
			this%head = 1
		else
			this%head = 1 + mod(this%head,capacity)
		end if

		this%used = this%used - 1

	end function

	function queue_any_peek(this) result(value)
		class(queue_any), intent(in) :: this

		class(*), allocatable :: value

		if (this%used == 0) then
			error stop "QUEUE_TYPE_NAME(T)" // ": queue is empty"
		end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(this%head)%value)
			allocate(value, source=item)
		end associate

	end function

	subroutine queue_any_clear(this)
		class(queue_any), intent(inout) :: this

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

		this%head = 1
		this%used = 0

	end subroutine

	pure integer function queue_any_size(this)
		class(queue_any), intent(in) :: this

		queue_any_size = this%used
	end function

	pure logical function queue_any_is_empty(this)
		class(queue_any), intent(in) :: this

		queue_any_is_empty = this%used == 0
	end function

	pure integer function queue_any_capacity(this)
		class(queue_any), intent(in) :: this

		if (allocated(this%items)) then
			queue_any_capacity = size(this%items)
		else
			queue_any_capacity = 0
		end if
	end function

	subroutine queue_any_grow(this)
		class(queue_any), intent(inout) :: this
!private

		type(queue_any_item), allocatable :: old(:)

		integer :: i, position, new_capacity, old_capacity

		call move_alloc(this%items,old)

		old_capacity = size(old)
		new_capacity = max(8,2*old_capacity)

		allocate(this%items(new_capacity))

		do i = 1,this%used
			position = 1 + mod(this%head - 1 + i - 1,old_capacity)

			call move_alloc(old(position)%value, this%items(i)%value)

		end do

		this%head = 1

	end subroutine

	function queue_any_get_iterator(this) result(it)
		class(queue_any), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(queue_any_iterator :: it)
		select type(it)
		type is (queue_any_iterator)
			it%queue => this
			it%index = this%head
			it%count = 0
			nullify(it%current)
		end select
	end function

	logical function queue_any_iterator_move_next(this)
		class(queue_any_iterator), target, intent(inout) :: this
!private
		integer :: capacity

		queue_any_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%queue)) return

		if (this%count >= this%queue%used) return

		capacity = size(this%queue%items)

		this%current => this%queue%items(this%index)%value

		this%index = 1 + mod(this%index,capacity)
		this%count = this%count + 1

		queue_any_iterator_move_next = .true.
	end function

	subroutine queue_any_iterator_reset(this)
		class(queue_any_iterator), intent(inout) :: this

		if (associated(this%queue)) then
			this%index = this%queue%head
		else
			this%index = 0
		end if

		this%count = 0
		nullify(this%current)
	end subroutine

	subroutine queue_any_iterator_assign(lhs,rhs)
		class(queue_any_iterator), intent(out) :: lhs
		type(queue_any_iterator), intent(in) :: rhs

		lhs%queue => rhs%queue
		lhs%index = rhs%index
		lhs%count = rhs%count
		lhs%current => rhs%current
	end subroutine

	subroutine queue_any_iterator_finalize(this)
		type(queue_any_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%queue)
	end subroutine

	subroutine queue_any_finalize(this)
		type(queue_any), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%head = 1
		this%used = 0
	end subroutine
end module

module collections_queue
    use collections_queue_int8
    use collections_queue_int16
    use collections_queue_int32
    use collections_queue_int64
    use collections_queue_real32
    use collections_queue_real64
#ifdef _R16
    use collections_queue_real128
#endif
    use collections_queue_complex32
    use collections_queue_complex64
#ifdef _R16
    use collections_queue_complex128
#endif
    use collections_queue_logical
    use collections_queue_string
    use collections_queue_object
    use collections_queue_equatable
    use collections_queue_any
end module

! Generated from include/Stack.t90 by tools/Update-Collections.ps1.
! Do not edit: change the template and regenerate.

module collections_stack_int8
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: stack_int8_iterator
		private
		class(stack_int8), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_int8_iterator_move_next
		procedure, pass(this), public :: reset     => stack_int8_iterator_reset

		procedure, pass(lhs), private :: assign => stack_int8_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_int8_iterator_finalize
	end type

	type, extends(iterable), public :: stack_int8
	private

		integer(i1), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_int8_push
		procedure, pass(this), public :: pop          => stack_int8_pop
		procedure, pass(this), public :: peek         => stack_int8_peek
		procedure, pass(this), public :: clear        => stack_int8_clear
		procedure, pass(this), public :: size         => stack_int8_size
		procedure, pass(this), public :: is_empty     => stack_int8_is_empty
		procedure, pass(this), public :: capacity     => stack_int8_capacity
		procedure, pass(this), public :: get_iterator  => stack_int8_get_iterator
		final :: stack_int8_finalize
	end type

	interface push
		module procedure :: stack_int8_push
	end interface

	interface pop
		module procedure :: stack_int8_pop
	end interface

	interface peek
		module procedure :: stack_int8_peek
	end interface

	interface clear
		module procedure :: stack_int8_clear
	end interface

	interface size
		module procedure :: stack_int8_size
	end interface

	interface is_empty
		module procedure :: stack_int8_is_empty
	end interface

	interface capacity
		module procedure :: stack_int8_capacity
	end interface

	interface get_iterator
		module procedure :: stack_int8_get_iterator
	end interface

	interface stack_int8
		module procedure :: stack_int8_from_array
		module procedure :: stack_int8_from_iterable
	end interface

contains

	function stack_int8_from_array(values) result(this)

		integer(i1), intent(in) :: values(:)

		type(stack_int8) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_int8_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_int8) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i1))
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_int8_push(this, value)
		class(stack_int8), intent(inout) :: this

		integer(i1), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_int8_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_int8_pop(this) result(value)
		class(stack_int8), intent(inout) :: this

		integer(i1) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_int8_peek(this) result(value)
		class(stack_int8), intent(in) :: this

		integer(i1) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_int8_clear(this)
		class(stack_int8), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_int8_size(this)
		class(stack_int8), intent(in) :: this

		stack_int8_size = this%used
	end function

	pure logical function stack_int8_is_empty(this)
		class(stack_int8), intent(in) :: this

		stack_int8_is_empty = this%used == 0
	end function

	pure integer function stack_int8_capacity(this)
		class(stack_int8), intent(in) :: this

		if (allocated(this%items)) then
			stack_int8_capacity = size(this%items)
		else
			stack_int8_capacity = 0
		end if
	end function

	subroutine stack_int8_grow(this)
		class(stack_int8), intent(inout) :: this

		integer(i1), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_int8_get_iterator(this) result(it)
		class(stack_int8), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_int8_iterator :: it)
		select type(it)
		type is (stack_int8_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_int8_iterator_move_next(this)
		class(stack_int8_iterator), target, intent(inout) :: this

		stack_int8_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_int8_iterator_move_next = .true.
	end function

	subroutine stack_int8_iterator_reset(this)
		class(stack_int8_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_int8_iterator_assign(lhs,rhs)
		class(stack_int8_iterator), intent(out) :: lhs
		type(stack_int8_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_int8_iterator_finalize(this)
		type(stack_int8_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_int8_finalize(this)
		type(stack_int8), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_stack_int16
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: stack_int16_iterator
		private
		class(stack_int16), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_int16_iterator_move_next
		procedure, pass(this), public :: reset     => stack_int16_iterator_reset

		procedure, pass(lhs), private :: assign => stack_int16_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_int16_iterator_finalize
	end type

	type, extends(iterable), public :: stack_int16
	private

		integer(i2), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_int16_push
		procedure, pass(this), public :: pop          => stack_int16_pop
		procedure, pass(this), public :: peek         => stack_int16_peek
		procedure, pass(this), public :: clear        => stack_int16_clear
		procedure, pass(this), public :: size         => stack_int16_size
		procedure, pass(this), public :: is_empty     => stack_int16_is_empty
		procedure, pass(this), public :: capacity     => stack_int16_capacity
		procedure, pass(this), public :: get_iterator  => stack_int16_get_iterator
		final :: stack_int16_finalize
	end type

	interface push
		module procedure :: stack_int16_push
	end interface

	interface pop
		module procedure :: stack_int16_pop
	end interface

	interface peek
		module procedure :: stack_int16_peek
	end interface

	interface clear
		module procedure :: stack_int16_clear
	end interface

	interface size
		module procedure :: stack_int16_size
	end interface

	interface is_empty
		module procedure :: stack_int16_is_empty
	end interface

	interface capacity
		module procedure :: stack_int16_capacity
	end interface

	interface get_iterator
		module procedure :: stack_int16_get_iterator
	end interface

	interface stack_int16
		module procedure :: stack_int16_from_array
		module procedure :: stack_int16_from_iterable
	end interface

contains

	function stack_int16_from_array(values) result(this)

		integer(i2), intent(in) :: values(:)

		type(stack_int16) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_int16_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_int16) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i2))
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_int16_push(this, value)
		class(stack_int16), intent(inout) :: this

		integer(i2), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_int16_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_int16_pop(this) result(value)
		class(stack_int16), intent(inout) :: this

		integer(i2) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_int16_peek(this) result(value)
		class(stack_int16), intent(in) :: this

		integer(i2) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_int16_clear(this)
		class(stack_int16), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_int16_size(this)
		class(stack_int16), intent(in) :: this

		stack_int16_size = this%used
	end function

	pure logical function stack_int16_is_empty(this)
		class(stack_int16), intent(in) :: this

		stack_int16_is_empty = this%used == 0
	end function

	pure integer function stack_int16_capacity(this)
		class(stack_int16), intent(in) :: this

		if (allocated(this%items)) then
			stack_int16_capacity = size(this%items)
		else
			stack_int16_capacity = 0
		end if
	end function

	subroutine stack_int16_grow(this)
		class(stack_int16), intent(inout) :: this

		integer(i2), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_int16_get_iterator(this) result(it)
		class(stack_int16), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_int16_iterator :: it)
		select type(it)
		type is (stack_int16_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_int16_iterator_move_next(this)
		class(stack_int16_iterator), target, intent(inout) :: this

		stack_int16_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_int16_iterator_move_next = .true.
	end function

	subroutine stack_int16_iterator_reset(this)
		class(stack_int16_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_int16_iterator_assign(lhs,rhs)
		class(stack_int16_iterator), intent(out) :: lhs
		type(stack_int16_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_int16_iterator_finalize(this)
		type(stack_int16_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_int16_finalize(this)
		type(stack_int16), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_stack_int32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: stack_int32_iterator
		private
		class(stack_int32), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_int32_iterator_move_next
		procedure, pass(this), public :: reset     => stack_int32_iterator_reset

		procedure, pass(lhs), private :: assign => stack_int32_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_int32_iterator_finalize
	end type

	type, extends(iterable), public :: stack_int32
	private

		integer(i4), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_int32_push
		procedure, pass(this), public :: pop          => stack_int32_pop
		procedure, pass(this), public :: peek         => stack_int32_peek
		procedure, pass(this), public :: clear        => stack_int32_clear
		procedure, pass(this), public :: size         => stack_int32_size
		procedure, pass(this), public :: is_empty     => stack_int32_is_empty
		procedure, pass(this), public :: capacity     => stack_int32_capacity
		procedure, pass(this), public :: get_iterator  => stack_int32_get_iterator
		final :: stack_int32_finalize
	end type

	interface push
		module procedure :: stack_int32_push
	end interface

	interface pop
		module procedure :: stack_int32_pop
	end interface

	interface peek
		module procedure :: stack_int32_peek
	end interface

	interface clear
		module procedure :: stack_int32_clear
	end interface

	interface size
		module procedure :: stack_int32_size
	end interface

	interface is_empty
		module procedure :: stack_int32_is_empty
	end interface

	interface capacity
		module procedure :: stack_int32_capacity
	end interface

	interface get_iterator
		module procedure :: stack_int32_get_iterator
	end interface

	interface stack_int32
		module procedure :: stack_int32_from_array
		module procedure :: stack_int32_from_iterable
	end interface

contains

	function stack_int32_from_array(values) result(this)

		integer(i4), intent(in) :: values(:)

		type(stack_int32) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_int32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_int32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i4))
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_int32_push(this, value)
		class(stack_int32), intent(inout) :: this

		integer(i4), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_int32_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_int32_pop(this) result(value)
		class(stack_int32), intent(inout) :: this

		integer(i4) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_int32_peek(this) result(value)
		class(stack_int32), intent(in) :: this

		integer(i4) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_int32_clear(this)
		class(stack_int32), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_int32_size(this)
		class(stack_int32), intent(in) :: this

		stack_int32_size = this%used
	end function

	pure logical function stack_int32_is_empty(this)
		class(stack_int32), intent(in) :: this

		stack_int32_is_empty = this%used == 0
	end function

	pure integer function stack_int32_capacity(this)
		class(stack_int32), intent(in) :: this

		if (allocated(this%items)) then
			stack_int32_capacity = size(this%items)
		else
			stack_int32_capacity = 0
		end if
	end function

	subroutine stack_int32_grow(this)
		class(stack_int32), intent(inout) :: this

		integer(i4), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_int32_get_iterator(this) result(it)
		class(stack_int32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_int32_iterator :: it)
		select type(it)
		type is (stack_int32_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_int32_iterator_move_next(this)
		class(stack_int32_iterator), target, intent(inout) :: this

		stack_int32_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_int32_iterator_move_next = .true.
	end function

	subroutine stack_int32_iterator_reset(this)
		class(stack_int32_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_int32_iterator_assign(lhs,rhs)
		class(stack_int32_iterator), intent(out) :: lhs
		type(stack_int32_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_int32_iterator_finalize(this)
		type(stack_int32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_int32_finalize(this)
		type(stack_int32), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_stack_int64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: stack_int64_iterator
		private
		class(stack_int64), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_int64_iterator_move_next
		procedure, pass(this), public :: reset     => stack_int64_iterator_reset

		procedure, pass(lhs), private :: assign => stack_int64_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_int64_iterator_finalize
	end type

	type, extends(iterable), public :: stack_int64
	private

		integer(i8), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_int64_push
		procedure, pass(this), public :: pop          => stack_int64_pop
		procedure, pass(this), public :: peek         => stack_int64_peek
		procedure, pass(this), public :: clear        => stack_int64_clear
		procedure, pass(this), public :: size         => stack_int64_size
		procedure, pass(this), public :: is_empty     => stack_int64_is_empty
		procedure, pass(this), public :: capacity     => stack_int64_capacity
		procedure, pass(this), public :: get_iterator  => stack_int64_get_iterator
		final :: stack_int64_finalize
	end type

	interface push
		module procedure :: stack_int64_push
	end interface

	interface pop
		module procedure :: stack_int64_pop
	end interface

	interface peek
		module procedure :: stack_int64_peek
	end interface

	interface clear
		module procedure :: stack_int64_clear
	end interface

	interface size
		module procedure :: stack_int64_size
	end interface

	interface is_empty
		module procedure :: stack_int64_is_empty
	end interface

	interface capacity
		module procedure :: stack_int64_capacity
	end interface

	interface get_iterator
		module procedure :: stack_int64_get_iterator
	end interface

	interface stack_int64
		module procedure :: stack_int64_from_array
		module procedure :: stack_int64_from_iterable
	end interface

contains

	function stack_int64_from_array(values) result(this)

		integer(i8), intent(in) :: values(:)

		type(stack_int64) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_int64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_int64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i8))
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_int64_push(this, value)
		class(stack_int64), intent(inout) :: this

		integer(i8), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_int64_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_int64_pop(this) result(value)
		class(stack_int64), intent(inout) :: this

		integer(i8) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_int64_peek(this) result(value)
		class(stack_int64), intent(in) :: this

		integer(i8) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_int64_clear(this)
		class(stack_int64), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_int64_size(this)
		class(stack_int64), intent(in) :: this

		stack_int64_size = this%used
	end function

	pure logical function stack_int64_is_empty(this)
		class(stack_int64), intent(in) :: this

		stack_int64_is_empty = this%used == 0
	end function

	pure integer function stack_int64_capacity(this)
		class(stack_int64), intent(in) :: this

		if (allocated(this%items)) then
			stack_int64_capacity = size(this%items)
		else
			stack_int64_capacity = 0
		end if
	end function

	subroutine stack_int64_grow(this)
		class(stack_int64), intent(inout) :: this

		integer(i8), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_int64_get_iterator(this) result(it)
		class(stack_int64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_int64_iterator :: it)
		select type(it)
		type is (stack_int64_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_int64_iterator_move_next(this)
		class(stack_int64_iterator), target, intent(inout) :: this

		stack_int64_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_int64_iterator_move_next = .true.
	end function

	subroutine stack_int64_iterator_reset(this)
		class(stack_int64_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_int64_iterator_assign(lhs,rhs)
		class(stack_int64_iterator), intent(out) :: lhs
		type(stack_int64_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_int64_iterator_finalize(this)
		type(stack_int64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_int64_finalize(this)
		type(stack_int64), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_stack_real32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: stack_real32_iterator
		private
		class(stack_real32), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_real32_iterator_move_next
		procedure, pass(this), public :: reset     => stack_real32_iterator_reset

		procedure, pass(lhs), private :: assign => stack_real32_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_real32_iterator_finalize
	end type

	type, extends(iterable), public :: stack_real32
	private

		real(r4), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_real32_push
		procedure, pass(this), public :: pop          => stack_real32_pop
		procedure, pass(this), public :: peek         => stack_real32_peek
		procedure, pass(this), public :: clear        => stack_real32_clear
		procedure, pass(this), public :: size         => stack_real32_size
		procedure, pass(this), public :: is_empty     => stack_real32_is_empty
		procedure, pass(this), public :: capacity     => stack_real32_capacity
		procedure, pass(this), public :: get_iterator  => stack_real32_get_iterator
		final :: stack_real32_finalize
	end type

	interface push
		module procedure :: stack_real32_push
	end interface

	interface pop
		module procedure :: stack_real32_pop
	end interface

	interface peek
		module procedure :: stack_real32_peek
	end interface

	interface clear
		module procedure :: stack_real32_clear
	end interface

	interface size
		module procedure :: stack_real32_size
	end interface

	interface is_empty
		module procedure :: stack_real32_is_empty
	end interface

	interface capacity
		module procedure :: stack_real32_capacity
	end interface

	interface get_iterator
		module procedure :: stack_real32_get_iterator
	end interface

	interface stack_real32
		module procedure :: stack_real32_from_array
		module procedure :: stack_real32_from_iterable
	end interface

contains

	function stack_real32_from_array(values) result(this)

		real(r4), intent(in) :: values(:)

		type(stack_real32) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_real32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_real32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r4))
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_real32_push(this, value)
		class(stack_real32), intent(inout) :: this

		real(r4), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_real32_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_real32_pop(this) result(value)
		class(stack_real32), intent(inout) :: this

		real(r4) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_real32_peek(this) result(value)
		class(stack_real32), intent(in) :: this

		real(r4) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_real32_clear(this)
		class(stack_real32), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_real32_size(this)
		class(stack_real32), intent(in) :: this

		stack_real32_size = this%used
	end function

	pure logical function stack_real32_is_empty(this)
		class(stack_real32), intent(in) :: this

		stack_real32_is_empty = this%used == 0
	end function

	pure integer function stack_real32_capacity(this)
		class(stack_real32), intent(in) :: this

		if (allocated(this%items)) then
			stack_real32_capacity = size(this%items)
		else
			stack_real32_capacity = 0
		end if
	end function

	subroutine stack_real32_grow(this)
		class(stack_real32), intent(inout) :: this

		real(r4), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_real32_get_iterator(this) result(it)
		class(stack_real32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_real32_iterator :: it)
		select type(it)
		type is (stack_real32_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_real32_iterator_move_next(this)
		class(stack_real32_iterator), target, intent(inout) :: this

		stack_real32_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_real32_iterator_move_next = .true.
	end function

	subroutine stack_real32_iterator_reset(this)
		class(stack_real32_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_real32_iterator_assign(lhs,rhs)
		class(stack_real32_iterator), intent(out) :: lhs
		type(stack_real32_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_real32_iterator_finalize(this)
		type(stack_real32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_real32_finalize(this)
		type(stack_real32), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_stack_real64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: stack_real64_iterator
		private
		class(stack_real64), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_real64_iterator_move_next
		procedure, pass(this), public :: reset     => stack_real64_iterator_reset

		procedure, pass(lhs), private :: assign => stack_real64_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_real64_iterator_finalize
	end type

	type, extends(iterable), public :: stack_real64
	private

		real(r8), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_real64_push
		procedure, pass(this), public :: pop          => stack_real64_pop
		procedure, pass(this), public :: peek         => stack_real64_peek
		procedure, pass(this), public :: clear        => stack_real64_clear
		procedure, pass(this), public :: size         => stack_real64_size
		procedure, pass(this), public :: is_empty     => stack_real64_is_empty
		procedure, pass(this), public :: capacity     => stack_real64_capacity
		procedure, pass(this), public :: get_iterator  => stack_real64_get_iterator
		final :: stack_real64_finalize
	end type

	interface push
		module procedure :: stack_real64_push
	end interface

	interface pop
		module procedure :: stack_real64_pop
	end interface

	interface peek
		module procedure :: stack_real64_peek
	end interface

	interface clear
		module procedure :: stack_real64_clear
	end interface

	interface size
		module procedure :: stack_real64_size
	end interface

	interface is_empty
		module procedure :: stack_real64_is_empty
	end interface

	interface capacity
		module procedure :: stack_real64_capacity
	end interface

	interface get_iterator
		module procedure :: stack_real64_get_iterator
	end interface

	interface stack_real64
		module procedure :: stack_real64_from_array
		module procedure :: stack_real64_from_iterable
	end interface

contains

	function stack_real64_from_array(values) result(this)

		real(r8), intent(in) :: values(:)

		type(stack_real64) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_real64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_real64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r8))
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_real64_push(this, value)
		class(stack_real64), intent(inout) :: this

		real(r8), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_real64_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_real64_pop(this) result(value)
		class(stack_real64), intent(inout) :: this

		real(r8) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_real64_peek(this) result(value)
		class(stack_real64), intent(in) :: this

		real(r8) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_real64_clear(this)
		class(stack_real64), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_real64_size(this)
		class(stack_real64), intent(in) :: this

		stack_real64_size = this%used
	end function

	pure logical function stack_real64_is_empty(this)
		class(stack_real64), intent(in) :: this

		stack_real64_is_empty = this%used == 0
	end function

	pure integer function stack_real64_capacity(this)
		class(stack_real64), intent(in) :: this

		if (allocated(this%items)) then
			stack_real64_capacity = size(this%items)
		else
			stack_real64_capacity = 0
		end if
	end function

	subroutine stack_real64_grow(this)
		class(stack_real64), intent(inout) :: this

		real(r8), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_real64_get_iterator(this) result(it)
		class(stack_real64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_real64_iterator :: it)
		select type(it)
		type is (stack_real64_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_real64_iterator_move_next(this)
		class(stack_real64_iterator), target, intent(inout) :: this

		stack_real64_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_real64_iterator_move_next = .true.
	end function

	subroutine stack_real64_iterator_reset(this)
		class(stack_real64_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_real64_iterator_assign(lhs,rhs)
		class(stack_real64_iterator), intent(out) :: lhs
		type(stack_real64_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_real64_iterator_finalize(this)
		type(stack_real64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_real64_finalize(this)
		type(stack_real64), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

#ifdef _R16

module collections_stack_real128
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: stack_real128_iterator
		private
		class(stack_real128), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_real128_iterator_move_next
		procedure, pass(this), public :: reset     => stack_real128_iterator_reset

		procedure, pass(lhs), private :: assign => stack_real128_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_real128_iterator_finalize
	end type

	type, extends(iterable), public :: stack_real128
	private

		real(r16), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_real128_push
		procedure, pass(this), public :: pop          => stack_real128_pop
		procedure, pass(this), public :: peek         => stack_real128_peek
		procedure, pass(this), public :: clear        => stack_real128_clear
		procedure, pass(this), public :: size         => stack_real128_size
		procedure, pass(this), public :: is_empty     => stack_real128_is_empty
		procedure, pass(this), public :: capacity     => stack_real128_capacity
		procedure, pass(this), public :: get_iterator  => stack_real128_get_iterator
		final :: stack_real128_finalize
	end type

	interface push
		module procedure :: stack_real128_push
	end interface

	interface pop
		module procedure :: stack_real128_pop
	end interface

	interface peek
		module procedure :: stack_real128_peek
	end interface

	interface clear
		module procedure :: stack_real128_clear
	end interface

	interface size
		module procedure :: stack_real128_size
	end interface

	interface is_empty
		module procedure :: stack_real128_is_empty
	end interface

	interface capacity
		module procedure :: stack_real128_capacity
	end interface

	interface get_iterator
		module procedure :: stack_real128_get_iterator
	end interface

	interface stack_real128
		module procedure :: stack_real128_from_array
		module procedure :: stack_real128_from_iterable
	end interface

contains

	function stack_real128_from_array(values) result(this)

		real(r16), intent(in) :: values(:)

		type(stack_real128) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_real128_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_real128) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r16))
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_real128_push(this, value)
		class(stack_real128), intent(inout) :: this

		real(r16), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_real128_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_real128_pop(this) result(value)
		class(stack_real128), intent(inout) :: this

		real(r16) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_real128_peek(this) result(value)
		class(stack_real128), intent(in) :: this

		real(r16) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_real128_clear(this)
		class(stack_real128), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_real128_size(this)
		class(stack_real128), intent(in) :: this

		stack_real128_size = this%used
	end function

	pure logical function stack_real128_is_empty(this)
		class(stack_real128), intent(in) :: this

		stack_real128_is_empty = this%used == 0
	end function

	pure integer function stack_real128_capacity(this)
		class(stack_real128), intent(in) :: this

		if (allocated(this%items)) then
			stack_real128_capacity = size(this%items)
		else
			stack_real128_capacity = 0
		end if
	end function

	subroutine stack_real128_grow(this)
		class(stack_real128), intent(inout) :: this

		real(r16), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_real128_get_iterator(this) result(it)
		class(stack_real128), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_real128_iterator :: it)
		select type(it)
		type is (stack_real128_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_real128_iterator_move_next(this)
		class(stack_real128_iterator), target, intent(inout) :: this

		stack_real128_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_real128_iterator_move_next = .true.
	end function

	subroutine stack_real128_iterator_reset(this)
		class(stack_real128_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_real128_iterator_assign(lhs,rhs)
		class(stack_real128_iterator), intent(out) :: lhs
		type(stack_real128_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_real128_iterator_finalize(this)
		type(stack_real128_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_real128_finalize(this)
		type(stack_real128), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

#endif

module collections_stack_complex32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: stack_complex32_iterator
		private
		class(stack_complex32), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_complex32_iterator_move_next
		procedure, pass(this), public :: reset     => stack_complex32_iterator_reset

		procedure, pass(lhs), private :: assign => stack_complex32_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_complex32_iterator_finalize
	end type

	type, extends(iterable), public :: stack_complex32
	private

		complex(r4), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_complex32_push
		procedure, pass(this), public :: pop          => stack_complex32_pop
		procedure, pass(this), public :: peek         => stack_complex32_peek
		procedure, pass(this), public :: clear        => stack_complex32_clear
		procedure, pass(this), public :: size         => stack_complex32_size
		procedure, pass(this), public :: is_empty     => stack_complex32_is_empty
		procedure, pass(this), public :: capacity     => stack_complex32_capacity
		procedure, pass(this), public :: get_iterator  => stack_complex32_get_iterator
		final :: stack_complex32_finalize
	end type

	interface push
		module procedure :: stack_complex32_push
	end interface

	interface pop
		module procedure :: stack_complex32_pop
	end interface

	interface peek
		module procedure :: stack_complex32_peek
	end interface

	interface clear
		module procedure :: stack_complex32_clear
	end interface

	interface size
		module procedure :: stack_complex32_size
	end interface

	interface is_empty
		module procedure :: stack_complex32_is_empty
	end interface

	interface capacity
		module procedure :: stack_complex32_capacity
	end interface

	interface get_iterator
		module procedure :: stack_complex32_get_iterator
	end interface

	interface stack_complex32
		module procedure :: stack_complex32_from_array
		module procedure :: stack_complex32_from_iterable
	end interface

contains

	function stack_complex32_from_array(values) result(this)

		complex(r4), intent(in) :: values(:)

		type(stack_complex32) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_complex32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_complex32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r4))
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_complex32_push(this, value)
		class(stack_complex32), intent(inout) :: this

		complex(r4), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_complex32_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_complex32_pop(this) result(value)
		class(stack_complex32), intent(inout) :: this

		complex(r4) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_complex32_peek(this) result(value)
		class(stack_complex32), intent(in) :: this

		complex(r4) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_complex32_clear(this)
		class(stack_complex32), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_complex32_size(this)
		class(stack_complex32), intent(in) :: this

		stack_complex32_size = this%used
	end function

	pure logical function stack_complex32_is_empty(this)
		class(stack_complex32), intent(in) :: this

		stack_complex32_is_empty = this%used == 0
	end function

	pure integer function stack_complex32_capacity(this)
		class(stack_complex32), intent(in) :: this

		if (allocated(this%items)) then
			stack_complex32_capacity = size(this%items)
		else
			stack_complex32_capacity = 0
		end if
	end function

	subroutine stack_complex32_grow(this)
		class(stack_complex32), intent(inout) :: this

		complex(r4), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_complex32_get_iterator(this) result(it)
		class(stack_complex32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_complex32_iterator :: it)
		select type(it)
		type is (stack_complex32_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_complex32_iterator_move_next(this)
		class(stack_complex32_iterator), target, intent(inout) :: this

		stack_complex32_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_complex32_iterator_move_next = .true.
	end function

	subroutine stack_complex32_iterator_reset(this)
		class(stack_complex32_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_complex32_iterator_assign(lhs,rhs)
		class(stack_complex32_iterator), intent(out) :: lhs
		type(stack_complex32_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_complex32_iterator_finalize(this)
		type(stack_complex32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_complex32_finalize(this)
		type(stack_complex32), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_stack_complex64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: stack_complex64_iterator
		private
		class(stack_complex64), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_complex64_iterator_move_next
		procedure, pass(this), public :: reset     => stack_complex64_iterator_reset

		procedure, pass(lhs), private :: assign => stack_complex64_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_complex64_iterator_finalize
	end type

	type, extends(iterable), public :: stack_complex64
	private

		complex(r8), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_complex64_push
		procedure, pass(this), public :: pop          => stack_complex64_pop
		procedure, pass(this), public :: peek         => stack_complex64_peek
		procedure, pass(this), public :: clear        => stack_complex64_clear
		procedure, pass(this), public :: size         => stack_complex64_size
		procedure, pass(this), public :: is_empty     => stack_complex64_is_empty
		procedure, pass(this), public :: capacity     => stack_complex64_capacity
		procedure, pass(this), public :: get_iterator  => stack_complex64_get_iterator
		final :: stack_complex64_finalize
	end type

	interface push
		module procedure :: stack_complex64_push
	end interface

	interface pop
		module procedure :: stack_complex64_pop
	end interface

	interface peek
		module procedure :: stack_complex64_peek
	end interface

	interface clear
		module procedure :: stack_complex64_clear
	end interface

	interface size
		module procedure :: stack_complex64_size
	end interface

	interface is_empty
		module procedure :: stack_complex64_is_empty
	end interface

	interface capacity
		module procedure :: stack_complex64_capacity
	end interface

	interface get_iterator
		module procedure :: stack_complex64_get_iterator
	end interface

	interface stack_complex64
		module procedure :: stack_complex64_from_array
		module procedure :: stack_complex64_from_iterable
	end interface

contains

	function stack_complex64_from_array(values) result(this)

		complex(r8), intent(in) :: values(:)

		type(stack_complex64) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_complex64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_complex64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r8))
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_complex64_push(this, value)
		class(stack_complex64), intent(inout) :: this

		complex(r8), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_complex64_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_complex64_pop(this) result(value)
		class(stack_complex64), intent(inout) :: this

		complex(r8) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_complex64_peek(this) result(value)
		class(stack_complex64), intent(in) :: this

		complex(r8) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_complex64_clear(this)
		class(stack_complex64), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_complex64_size(this)
		class(stack_complex64), intent(in) :: this

		stack_complex64_size = this%used
	end function

	pure logical function stack_complex64_is_empty(this)
		class(stack_complex64), intent(in) :: this

		stack_complex64_is_empty = this%used == 0
	end function

	pure integer function stack_complex64_capacity(this)
		class(stack_complex64), intent(in) :: this

		if (allocated(this%items)) then
			stack_complex64_capacity = size(this%items)
		else
			stack_complex64_capacity = 0
		end if
	end function

	subroutine stack_complex64_grow(this)
		class(stack_complex64), intent(inout) :: this

		complex(r8), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_complex64_get_iterator(this) result(it)
		class(stack_complex64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_complex64_iterator :: it)
		select type(it)
		type is (stack_complex64_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_complex64_iterator_move_next(this)
		class(stack_complex64_iterator), target, intent(inout) :: this

		stack_complex64_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_complex64_iterator_move_next = .true.
	end function

	subroutine stack_complex64_iterator_reset(this)
		class(stack_complex64_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_complex64_iterator_assign(lhs,rhs)
		class(stack_complex64_iterator), intent(out) :: lhs
		type(stack_complex64_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_complex64_iterator_finalize(this)
		type(stack_complex64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_complex64_finalize(this)
		type(stack_complex64), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

#ifdef _R16

module collections_stack_complex128
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: stack_complex128_iterator
		private
		class(stack_complex128), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_complex128_iterator_move_next
		procedure, pass(this), public :: reset     => stack_complex128_iterator_reset

		procedure, pass(lhs), private :: assign => stack_complex128_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_complex128_iterator_finalize
	end type

	type, extends(iterable), public :: stack_complex128
	private

		complex(r16), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_complex128_push
		procedure, pass(this), public :: pop          => stack_complex128_pop
		procedure, pass(this), public :: peek         => stack_complex128_peek
		procedure, pass(this), public :: clear        => stack_complex128_clear
		procedure, pass(this), public :: size         => stack_complex128_size
		procedure, pass(this), public :: is_empty     => stack_complex128_is_empty
		procedure, pass(this), public :: capacity     => stack_complex128_capacity
		procedure, pass(this), public :: get_iterator  => stack_complex128_get_iterator
		final :: stack_complex128_finalize
	end type

	interface push
		module procedure :: stack_complex128_push
	end interface

	interface pop
		module procedure :: stack_complex128_pop
	end interface

	interface peek
		module procedure :: stack_complex128_peek
	end interface

	interface clear
		module procedure :: stack_complex128_clear
	end interface

	interface size
		module procedure :: stack_complex128_size
	end interface

	interface is_empty
		module procedure :: stack_complex128_is_empty
	end interface

	interface capacity
		module procedure :: stack_complex128_capacity
	end interface

	interface get_iterator
		module procedure :: stack_complex128_get_iterator
	end interface

	interface stack_complex128
		module procedure :: stack_complex128_from_array
		module procedure :: stack_complex128_from_iterable
	end interface

contains

	function stack_complex128_from_array(values) result(this)

		complex(r16), intent(in) :: values(:)

		type(stack_complex128) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_complex128_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_complex128) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r16))
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_complex128_push(this, value)
		class(stack_complex128), intent(inout) :: this

		complex(r16), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_complex128_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_complex128_pop(this) result(value)
		class(stack_complex128), intent(inout) :: this

		complex(r16) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_complex128_peek(this) result(value)
		class(stack_complex128), intent(in) :: this

		complex(r16) :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_complex128_clear(this)
		class(stack_complex128), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_complex128_size(this)
		class(stack_complex128), intent(in) :: this

		stack_complex128_size = this%used
	end function

	pure logical function stack_complex128_is_empty(this)
		class(stack_complex128), intent(in) :: this

		stack_complex128_is_empty = this%used == 0
	end function

	pure integer function stack_complex128_capacity(this)
		class(stack_complex128), intent(in) :: this

		if (allocated(this%items)) then
			stack_complex128_capacity = size(this%items)
		else
			stack_complex128_capacity = 0
		end if
	end function

	subroutine stack_complex128_grow(this)
		class(stack_complex128), intent(inout) :: this

		complex(r16), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_complex128_get_iterator(this) result(it)
		class(stack_complex128), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_complex128_iterator :: it)
		select type(it)
		type is (stack_complex128_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_complex128_iterator_move_next(this)
		class(stack_complex128_iterator), target, intent(inout) :: this

		stack_complex128_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_complex128_iterator_move_next = .true.
	end function

	subroutine stack_complex128_iterator_reset(this)
		class(stack_complex128_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_complex128_iterator_assign(lhs,rhs)
		class(stack_complex128_iterator), intent(out) :: lhs
		type(stack_complex128_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_complex128_iterator_finalize(this)
		type(stack_complex128_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_complex128_finalize(this)
		type(stack_complex128), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

#endif

module collections_stack_logical
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: stack_logical_iterator
		private
		class(stack_logical), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_logical_iterator_move_next
		procedure, pass(this), public :: reset     => stack_logical_iterator_reset

		procedure, pass(lhs), private :: assign => stack_logical_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_logical_iterator_finalize
	end type

	type, extends(iterable), public :: stack_logical
	private

		logical, allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_logical_push
		procedure, pass(this), public :: pop          => stack_logical_pop
		procedure, pass(this), public :: peek         => stack_logical_peek
		procedure, pass(this), public :: clear        => stack_logical_clear
		procedure, pass(this), public :: size         => stack_logical_size
		procedure, pass(this), public :: is_empty     => stack_logical_is_empty
		procedure, pass(this), public :: capacity     => stack_logical_capacity
		procedure, pass(this), public :: get_iterator  => stack_logical_get_iterator
		final :: stack_logical_finalize
	end type

	interface push
		module procedure :: stack_logical_push
	end interface

	interface pop
		module procedure :: stack_logical_pop
	end interface

	interface peek
		module procedure :: stack_logical_peek
	end interface

	interface clear
		module procedure :: stack_logical_clear
	end interface

	interface size
		module procedure :: stack_logical_size
	end interface

	interface is_empty
		module procedure :: stack_logical_is_empty
	end interface

	interface capacity
		module procedure :: stack_logical_capacity
	end interface

	interface get_iterator
		module procedure :: stack_logical_get_iterator
	end interface

	interface stack_logical
		module procedure :: stack_logical_from_array
		module procedure :: stack_logical_from_iterable
	end interface

contains

	function stack_logical_from_array(values) result(this)

		logical, intent(in) :: values(:)

		type(stack_logical) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_logical_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_logical) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (logical)
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_logical_push(this, value)
		class(stack_logical), intent(inout) :: this

		logical, intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_logical_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	function stack_logical_pop(this) result(value)
		class(stack_logical), intent(inout) :: this

		logical :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

		this%used = this%used - 1
	end function

	function stack_logical_peek(this) result(value)
		class(stack_logical), intent(in) :: this

		logical :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)

	end function

	subroutine stack_logical_clear(this)
		class(stack_logical), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function stack_logical_size(this)
		class(stack_logical), intent(in) :: this

		stack_logical_size = this%used
	end function

	pure logical function stack_logical_is_empty(this)
		class(stack_logical), intent(in) :: this

		stack_logical_is_empty = this%used == 0
	end function

	pure integer function stack_logical_capacity(this)
		class(stack_logical), intent(in) :: this

		if (allocated(this%items)) then
			stack_logical_capacity = size(this%items)
		else
			stack_logical_capacity = 0
		end if
	end function

	subroutine stack_logical_grow(this)
		class(stack_logical), intent(inout) :: this

		logical, allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function stack_logical_get_iterator(this) result(it)
		class(stack_logical), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_logical_iterator :: it)
		select type(it)
		type is (stack_logical_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_logical_iterator_move_next(this)
		class(stack_logical_iterator), target, intent(inout) :: this

		stack_logical_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)

		this%index = this%index - 1

		stack_logical_iterator_move_next = .true.
	end function

	subroutine stack_logical_iterator_reset(this)
		class(stack_logical_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_logical_iterator_assign(lhs,rhs)
		class(stack_logical_iterator), intent(out) :: lhs
		type(stack_logical_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_logical_iterator_finalize(this)
		type(stack_logical_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_logical_finalize(this)
		type(stack_logical), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_stack_string
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: stack_string_item
		character(:), allocatable :: value
	end type

	type, extends(iterator), public :: stack_string_iterator
		private
		class(stack_string), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_string_iterator_move_next
		procedure, pass(this), public :: reset     => stack_string_iterator_reset

		procedure, pass(lhs), private :: assign => stack_string_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_string_iterator_finalize
	end type

	type, extends(iterable), public :: stack_string
	private

		type(stack_string_item), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_string_push
		procedure, pass(this), public :: pop          => stack_string_pop
		procedure, pass(this), public :: peek         => stack_string_peek
		procedure, pass(this), public :: clear        => stack_string_clear
		procedure, pass(this), public :: size         => stack_string_size
		procedure, pass(this), public :: is_empty     => stack_string_is_empty
		procedure, pass(this), public :: capacity     => stack_string_capacity
		procedure, pass(this), public :: get_iterator  => stack_string_get_iterator
		final :: stack_string_finalize
	end type

	interface push
		module procedure :: stack_string_push
	end interface

	interface pop
		module procedure :: stack_string_pop
	end interface

	interface peek
		module procedure :: stack_string_peek
	end interface

	interface clear
		module procedure :: stack_string_clear
	end interface

	interface size
		module procedure :: stack_string_size
	end interface

	interface is_empty
		module procedure :: stack_string_is_empty
	end interface

	interface capacity
		module procedure :: stack_string_capacity
	end interface

	interface get_iterator
		module procedure :: stack_string_get_iterator
	end interface

	interface stack_string
		module procedure :: stack_string_from_array
		module procedure :: stack_string_from_iterable
	end interface

contains

	function stack_string_from_array(values) result(this)

		character(*), intent(in) :: values(:)

		type(stack_string) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_string_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_string) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (character(*))
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_string_push(this, value)
		class(stack_string), intent(inout) :: this

		character(*), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_string_grow(this)
		end if

		this%used = this%used + 1

		allocate(this%items(this%used)%value, source=value)

	end subroutine

	function stack_string_pop(this) result(value)
		class(stack_string), intent(inout) :: this

		character(:), allocatable :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(this%used)%value)
			allocate(value, source=item)
		end associate

		this%used = this%used - 1
	end function

	function stack_string_peek(this) result(value)
		class(stack_string), intent(in) :: this

		character(:), allocatable :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)%value

	end function

	subroutine stack_string_clear(this)
		class(stack_string), intent(inout) :: this

!private
		integer :: i

		do i = 1,this%used
			if (allocated(this%items(i)%value)) then
				deallocate(this%items(i)%value)
			end if
		end do

		this%used = 0
	end subroutine

	pure integer function stack_string_size(this)
		class(stack_string), intent(in) :: this

		stack_string_size = this%used
	end function

	pure logical function stack_string_is_empty(this)
		class(stack_string), intent(in) :: this

		stack_string_is_empty = this%used == 0
	end function

	pure integer function stack_string_capacity(this)
		class(stack_string), intent(in) :: this

		if (allocated(this%items)) then
			stack_string_capacity = size(this%items)
		else
			stack_string_capacity = 0
		end if
	end function

	subroutine stack_string_grow(this)
		class(stack_string), intent(inout) :: this

		type(stack_string_item), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		do i = 1,this%used
			call move_alloc(old(i)%value,this%items(i)%value)
		end do

	end subroutine

	function stack_string_get_iterator(this) result(it)
		class(stack_string), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_string_iterator :: it)
		select type(it)
		type is (stack_string_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_string_iterator_move_next(this)
		class(stack_string_iterator), target, intent(inout) :: this

		stack_string_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)%value

		this%index = this%index - 1

		stack_string_iterator_move_next = .true.
	end function

	subroutine stack_string_iterator_reset(this)
		class(stack_string_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_string_iterator_assign(lhs,rhs)
		class(stack_string_iterator), intent(out) :: lhs
		type(stack_string_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_string_iterator_finalize(this)
		type(stack_string_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_string_finalize(this)
		type(stack_string), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_stack_equatable
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: stack_equatable_item
		class(equatable), allocatable :: value
	end type

	type, extends(iterator), public :: stack_equatable_iterator
		private
		class(stack_equatable), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_equatable_iterator_move_next
		procedure, pass(this), public :: reset     => stack_equatable_iterator_reset

		procedure, pass(lhs), private :: assign => stack_equatable_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_equatable_iterator_finalize
	end type

	type, extends(iterable), public :: stack_equatable
	private

		type(stack_equatable_item), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_equatable_push
		procedure, pass(this), public :: pop          => stack_equatable_pop
		procedure, pass(this), public :: peek         => stack_equatable_peek
		procedure, pass(this), public :: clear        => stack_equatable_clear
		procedure, pass(this), public :: size         => stack_equatable_size
		procedure, pass(this), public :: is_empty     => stack_equatable_is_empty
		procedure, pass(this), public :: capacity     => stack_equatable_capacity
		procedure, pass(this), public :: get_iterator  => stack_equatable_get_iterator
		final :: stack_equatable_finalize
	end type

	interface push
		module procedure :: stack_equatable_push
	end interface

	interface pop
		module procedure :: stack_equatable_pop
	end interface

	interface peek
		module procedure :: stack_equatable_peek
	end interface

	interface clear
		module procedure :: stack_equatable_clear
	end interface

	interface size
		module procedure :: stack_equatable_size
	end interface

	interface is_empty
		module procedure :: stack_equatable_is_empty
	end interface

	interface capacity
		module procedure :: stack_equatable_capacity
	end interface

	interface get_iterator
		module procedure :: stack_equatable_get_iterator
	end interface

	interface stack_equatable
		module procedure :: stack_equatable_from_array
		module procedure :: stack_equatable_from_iterable
	end interface

contains

	function stack_equatable_from_array(values) result(this)

		class(equatable), intent(in) :: values(:)

		type(stack_equatable) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_equatable_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_equatable) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			class is (equatable)
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_equatable_push(this, value)
		class(stack_equatable), intent(inout) :: this

		class(equatable), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_equatable_grow(this)
		end if

		this%used = this%used + 1

		allocate(this%items(this%used)%value, source=value)

	end subroutine

	function stack_equatable_pop(this) result(value)
		class(stack_equatable), intent(inout) :: this

		class(equatable), allocatable :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(this%used)%value)
			allocate(value, source=item)
		end associate

		this%used = this%used - 1
	end function

	function stack_equatable_peek(this) result(value)
		class(stack_equatable), intent(in) :: this

		class(equatable), allocatable :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)%value

	end function

	subroutine stack_equatable_clear(this)
		class(stack_equatable), intent(inout) :: this

!private
		integer :: i

		do i = 1,this%used
			if (allocated(this%items(i)%value)) then
				deallocate(this%items(i)%value)
			end if
		end do

		this%used = 0
	end subroutine

	pure integer function stack_equatable_size(this)
		class(stack_equatable), intent(in) :: this

		stack_equatable_size = this%used
	end function

	pure logical function stack_equatable_is_empty(this)
		class(stack_equatable), intent(in) :: this

		stack_equatable_is_empty = this%used == 0
	end function

	pure integer function stack_equatable_capacity(this)
		class(stack_equatable), intent(in) :: this

		if (allocated(this%items)) then
			stack_equatable_capacity = size(this%items)
		else
			stack_equatable_capacity = 0
		end if
	end function

	subroutine stack_equatable_grow(this)
		class(stack_equatable), intent(inout) :: this

		type(stack_equatable_item), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		do i = 1,this%used
			call move_alloc(old(i)%value,this%items(i)%value)
		end do

	end subroutine

	function stack_equatable_get_iterator(this) result(it)
		class(stack_equatable), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_equatable_iterator :: it)
		select type(it)
		type is (stack_equatable_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_equatable_iterator_move_next(this)
		class(stack_equatable_iterator), target, intent(inout) :: this

		stack_equatable_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)%value

		this%index = this%index - 1

		stack_equatable_iterator_move_next = .true.
	end function

	subroutine stack_equatable_iterator_reset(this)
		class(stack_equatable_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_equatable_iterator_assign(lhs,rhs)
		class(stack_equatable_iterator), intent(out) :: lhs
		type(stack_equatable_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_equatable_iterator_finalize(this)
		type(stack_equatable_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_equatable_finalize(this)
		type(stack_equatable), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_stack_object
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: stack_object_item
		class(object), allocatable :: value
	end type

	type, extends(iterator), public :: stack_object_iterator
		private
		class(stack_object), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_object_iterator_move_next
		procedure, pass(this), public :: reset     => stack_object_iterator_reset

		procedure, pass(lhs), private :: assign => stack_object_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_object_iterator_finalize
	end type

	type, extends(iterable), public :: stack_object
	private

		type(stack_object_item), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_object_push
		procedure, pass(this), public :: pop          => stack_object_pop
		procedure, pass(this), public :: peek         => stack_object_peek
		procedure, pass(this), public :: clear        => stack_object_clear
		procedure, pass(this), public :: size         => stack_object_size
		procedure, pass(this), public :: is_empty     => stack_object_is_empty
		procedure, pass(this), public :: capacity     => stack_object_capacity
		procedure, pass(this), public :: get_iterator  => stack_object_get_iterator
		final :: stack_object_finalize
	end type

	interface push
		module procedure :: stack_object_push
	end interface

	interface pop
		module procedure :: stack_object_pop
	end interface

	interface peek
		module procedure :: stack_object_peek
	end interface

	interface clear
		module procedure :: stack_object_clear
	end interface

	interface size
		module procedure :: stack_object_size
	end interface

	interface is_empty
		module procedure :: stack_object_is_empty
	end interface

	interface capacity
		module procedure :: stack_object_capacity
	end interface

	interface get_iterator
		module procedure :: stack_object_get_iterator
	end interface

	interface stack_object
		module procedure :: stack_object_from_array
		module procedure :: stack_object_from_iterable
	end interface

contains

	function stack_object_from_array(values) result(this)

		class(object), intent(in) :: values(:)

		type(stack_object) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_object_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_object) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			class is (object)
				call this%push(value)
			class default
				error stop "STACK_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine stack_object_push(this, value)
		class(stack_object), intent(inout) :: this

		class(object), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_object_grow(this)
		end if

		this%used = this%used + 1

		allocate(this%items(this%used)%value, source=value)

	end subroutine

	function stack_object_pop(this) result(value)
		class(stack_object), intent(inout) :: this

		class(object), allocatable :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(this%used)%value)
			allocate(value, source=item)
		end associate

		this%used = this%used - 1
	end function

	function stack_object_peek(this) result(value)
		class(stack_object), intent(in) :: this

		class(object), allocatable :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)%value

	end function

	subroutine stack_object_clear(this)
		class(stack_object), intent(inout) :: this

!private
		integer :: i

		do i = 1,this%used
			if (allocated(this%items(i)%value)) then
				deallocate(this%items(i)%value)
			end if
		end do

		this%used = 0
	end subroutine

	pure integer function stack_object_size(this)
		class(stack_object), intent(in) :: this

		stack_object_size = this%used
	end function

	pure logical function stack_object_is_empty(this)
		class(stack_object), intent(in) :: this

		stack_object_is_empty = this%used == 0
	end function

	pure integer function stack_object_capacity(this)
		class(stack_object), intent(in) :: this

		if (allocated(this%items)) then
			stack_object_capacity = size(this%items)
		else
			stack_object_capacity = 0
		end if
	end function

	subroutine stack_object_grow(this)
		class(stack_object), intent(inout) :: this

		type(stack_object_item), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		do i = 1,this%used
			call move_alloc(old(i)%value,this%items(i)%value)
		end do

	end subroutine

	function stack_object_get_iterator(this) result(it)
		class(stack_object), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_object_iterator :: it)
		select type(it)
		type is (stack_object_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_object_iterator_move_next(this)
		class(stack_object_iterator), target, intent(inout) :: this

		stack_object_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)%value

		this%index = this%index - 1

		stack_object_iterator_move_next = .true.
	end function

	subroutine stack_object_iterator_reset(this)
		class(stack_object_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_object_iterator_assign(lhs,rhs)
		class(stack_object_iterator), intent(out) :: lhs
		type(stack_object_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_object_iterator_finalize(this)
		type(stack_object_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_object_finalize(this)
		type(stack_object), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_stack_any
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: stack_any_item
		class(*), allocatable :: value
	end type

	type, extends(iterator), public :: stack_any_iterator
		private
		class(stack_any), pointer :: stack => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => stack_any_iterator_move_next
		procedure, pass(this), public :: reset     => stack_any_iterator_reset

		procedure, pass(lhs), private :: assign => stack_any_iterator_assign
		generic :: assignment(=) => assign

		final :: stack_any_iterator_finalize
	end type

	type, extends(iterable), public :: stack_any
	private

		type(stack_any_item), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: push         => stack_any_push
		procedure, pass(this), public :: pop          => stack_any_pop
		procedure, pass(this), public :: peek         => stack_any_peek
		procedure, pass(this), public :: clear        => stack_any_clear
		procedure, pass(this), public :: size         => stack_any_size
		procedure, pass(this), public :: is_empty     => stack_any_is_empty
		procedure, pass(this), public :: capacity     => stack_any_capacity
		procedure, pass(this), public :: get_iterator  => stack_any_get_iterator
		final :: stack_any_finalize
	end type

	interface push
		module procedure :: stack_any_push
	end interface

	interface pop
		module procedure :: stack_any_pop
	end interface

	interface peek
		module procedure :: stack_any_peek
	end interface

	interface clear
		module procedure :: stack_any_clear
	end interface

	interface size
		module procedure :: stack_any_size
	end interface

	interface is_empty
		module procedure :: stack_any_is_empty
	end interface

	interface capacity
		module procedure :: stack_any_capacity
	end interface

	interface get_iterator
		module procedure :: stack_any_get_iterator
	end interface

	interface stack_any
		module procedure :: stack_any_from_array
		module procedure :: stack_any_from_iterable
	end interface

contains

	function stack_any_from_array(values) result(this)

		class(*), intent(in) :: values(:)

		type(stack_any) :: this
		integer :: i

		do i = 1, size(values)
			call this%push(values(i))
		end do
	end function

	function stack_any_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(stack_any) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			call this%push(it%current)

		end do
	end function

	subroutine stack_any_push(this, value)
		class(stack_any), intent(inout) :: this

		class(*), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call stack_any_grow(this)
		end if

		this%used = this%used + 1

		allocate(this%items(this%used)%value, source=value)

	end subroutine

	function stack_any_pop(this) result(value)
		class(stack_any), intent(inout) :: this

		class(*), allocatable :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		if (allocated(this%items(this%used)%value)) then
			select type (v => this%items(this%used)%value)
            type is (character(*))
                allocate(value, source = v)
                deallocate(this%items(this%used)%value)
            class default
                call move_alloc(this%items(this%used)%value, value)
            end select
		end if

		this%used = this%used - 1
	end function

	function stack_any_peek(this) result(value)
		class(stack_any), intent(in) :: this

		class(*), allocatable :: value

		if (this%used == 0) then
			error stop "STACK_TYPE_NAME(T)" // ": stack is empty"
		end if

		value = this%items(this%used)%value

	end function

	subroutine stack_any_clear(this)
		class(stack_any), intent(inout) :: this

!private
		integer :: i

		do i = 1,this%used
			if (allocated(this%items(i)%value)) then
				deallocate(this%items(i)%value)
			end if
		end do

		this%used = 0
	end subroutine

	pure integer function stack_any_size(this)
		class(stack_any), intent(in) :: this

		stack_any_size = this%used
	end function

	pure logical function stack_any_is_empty(this)
		class(stack_any), intent(in) :: this

		stack_any_is_empty = this%used == 0
	end function

	pure integer function stack_any_capacity(this)
		class(stack_any), intent(in) :: this

		if (allocated(this%items)) then
			stack_any_capacity = size(this%items)
		else
			stack_any_capacity = 0
		end if
	end function

	subroutine stack_any_grow(this)
		class(stack_any), intent(inout) :: this

		type(stack_any_item), allocatable :: old(:)

		integer :: i, new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))
		allocate(this%items(new_capacity))

		do i = 1,this%used
			call move_alloc(old(i)%value,this%items(i)%value)
		end do

	end subroutine

	function stack_any_get_iterator(this) result(it)
		class(stack_any), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(stack_any_iterator :: it)
		select type(it)
		type is (stack_any_iterator)
			it%stack => this
			it%index = this%used
			nullify(it%current)
		end select
	end function

	logical function stack_any_iterator_move_next(this)
		class(stack_any_iterator), target, intent(inout) :: this

		stack_any_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%stack)) return
		if (this%index < 1) return

		this%current => this%stack%items(this%index)%value

		this%index = this%index - 1

		stack_any_iterator_move_next = .true.
	end function

	subroutine stack_any_iterator_reset(this)
		class(stack_any_iterator), intent(inout) :: this

		if (associated(this%stack)) then
			this%index = this%stack%used
		else
			this%index = 0
		end if

		nullify(this%current)
	end subroutine

	subroutine stack_any_iterator_assign(lhs,rhs)
		class(stack_any_iterator), intent(out) :: lhs
		type(stack_any_iterator), intent(in) :: rhs

		lhs%stack => rhs%stack
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine stack_any_iterator_finalize(this)
		type(stack_any_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%stack)
	end subroutine

	subroutine stack_any_finalize(this)
		type(stack_any), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)
		this%used = 0
	end subroutine
end module

module collections_stack
    use collections_stack_int8
    use collections_stack_int16
    use collections_stack_int32
    use collections_stack_int64
    use collections_stack_real32
    use collections_stack_real64
#ifdef _R16
    use collections_stack_real128
#endif
    use collections_stack_complex32
    use collections_stack_complex64
#ifdef _R16
    use collections_stack_complex128
#endif
    use collections_stack_logical
    use collections_stack_string
    use collections_stack_object
    use collections_stack_equatable
    use collections_stack_any
end module

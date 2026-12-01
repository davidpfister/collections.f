! Generated from include/Set.t90 by tools/Update-Collections.ps1.
! Do not edit: change the template and regenerate.

module collections_set_int8
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_int8_item
		integer(i1) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_int8_iterator
	private
		class(set_int8), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_int8_iterator_move_next
		procedure, pass(this), public :: reset => set_int8_iterator_reset
		procedure, pass(lhs), private :: assign => set_int8_iterator_assign
		generic :: assignment(=) => assign
		final :: set_int8_iterator_finalize
	end type

	type, extends(iterable), public :: set_int8
	private
		type(set_int8_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_int8_add
		procedure, pass(this), public :: remove => set_int8_remove
		procedure, pass(this), public :: contains => set_int8_contains
		procedure, pass(this), public :: clear => set_int8_clear
		procedure, pass(this), public :: size => set_int8_size
		procedure, pass(this), public :: is_empty => set_int8_is_empty
		procedure, pass(this), public :: capacity => set_int8_capacity
		procedure, pass(this), public :: get_iterator => set_int8_get_iterator
		final :: set_int8_finalize
	end type

	interface add
		module procedure :: set_int8_add
	end interface

	interface remove
		module procedure :: set_int8_remove
	end interface

	interface contains
		module procedure :: set_int8_contains
	end interface

	interface clear
		module procedure :: set_int8_clear
	end interface

	interface size
		module procedure :: set_int8_size
	end interface

	interface is_empty
		module procedure :: set_int8_is_empty
	end interface

	interface capacity
		module procedure :: set_int8_capacity
	end interface

	interface get_iterator
		module procedure :: set_int8_get_iterator
	end interface

	interface set_int8
		module procedure :: set_int8_from_array
		module procedure :: set_int8_from_iterable
	end interface

contains

	function set_int8_from_array(values) result(this)

		integer(i1), intent(in) :: values(:)

		type(set_int8) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_int8_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_int8) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i1))
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_int8_hash(key) result(hash)
		integer(i1), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_int8_key_equal(lhs, rhs) result(equal)
		integer(i1), intent(in) :: lhs
		integer(i1), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_int8_bucket(this, hash) result(bucket)
		class(set_int8), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_int8_find_slot(this, key, hash) result(slot)
		class(set_int8), intent(in) :: this
		integer(i1), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_int8_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_int8_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_int8_contains(this, key)
		class(set_int8), intent(in) :: this
		integer(i1), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_int8_hash(key)

		set_int8_contains = set_int8_find_slot(this, key, hash) /= 0
	end function

	subroutine set_int8_add(this, key)
		class(set_int8), intent(inout) :: this
		integer(i1), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_int8_hash(key)

		slot = set_int8_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_int8_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_int8_grow(this)
		end if

		slot = set_int8_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_int8_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_int8_free_slot(this) result(slot)
		class(set_int8), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_int8_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_int8_remove(this, key)
		class(set_int8), intent(inout) :: this
		integer(i1), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_int8_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_int8_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_int8_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_int8_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_int8_release(this, slot)
		class(set_int8), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_int8_clear(this)
		class(set_int8), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_int8_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_int8_size(this)
		class(set_int8), intent(in) :: this

		set_int8_size = this%used
	end function

	pure logical function set_int8_is_empty(this)
		class(set_int8), intent(in) :: this

		set_int8_is_empty = this%used == 0
	end function

	pure integer function set_int8_capacity(this)
		class(set_int8), intent(in) :: this

		if (allocated(this%items)) then
			set_int8_capacity = size(this%items)
		else
			set_int8_capacity = 0
		end if
	end function

	subroutine set_int8_allocate(this, capacity)
		class(set_int8), intent(inout) :: this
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

	subroutine set_int8_grow(this)
		class(set_int8), intent(inout) :: this
!private
		type(set_int8_item), allocatable :: old(:)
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

			bucket = set_int8_bucket(this, this%items(i)%hash)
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

	function set_int8_get_iterator(this) result(it)
		class(set_int8), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_int8_iterator :: it)
		select type(it)
		type is (set_int8_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_int8_iterator_move_next(this)
		class(set_int8_iterator), target, intent(inout) :: this
!private
		set_int8_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_int8_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_int8_iterator_reset(this)
		class(set_int8_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_int8_iterator_assign(lhs, rhs)
		class(set_int8_iterator), intent(out) :: lhs
		type(set_int8_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_int8_iterator_finalize(this)
		type(set_int8_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_int8_finalize(this)
		type(set_int8), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_int8_release(this, i)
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

module collections_set_int16
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_int16_item
		integer(i2) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_int16_iterator
	private
		class(set_int16), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_int16_iterator_move_next
		procedure, pass(this), public :: reset => set_int16_iterator_reset
		procedure, pass(lhs), private :: assign => set_int16_iterator_assign
		generic :: assignment(=) => assign
		final :: set_int16_iterator_finalize
	end type

	type, extends(iterable), public :: set_int16
	private
		type(set_int16_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_int16_add
		procedure, pass(this), public :: remove => set_int16_remove
		procedure, pass(this), public :: contains => set_int16_contains
		procedure, pass(this), public :: clear => set_int16_clear
		procedure, pass(this), public :: size => set_int16_size
		procedure, pass(this), public :: is_empty => set_int16_is_empty
		procedure, pass(this), public :: capacity => set_int16_capacity
		procedure, pass(this), public :: get_iterator => set_int16_get_iterator
		final :: set_int16_finalize
	end type

	interface add
		module procedure :: set_int16_add
	end interface

	interface remove
		module procedure :: set_int16_remove
	end interface

	interface contains
		module procedure :: set_int16_contains
	end interface

	interface clear
		module procedure :: set_int16_clear
	end interface

	interface size
		module procedure :: set_int16_size
	end interface

	interface is_empty
		module procedure :: set_int16_is_empty
	end interface

	interface capacity
		module procedure :: set_int16_capacity
	end interface

	interface get_iterator
		module procedure :: set_int16_get_iterator
	end interface

	interface set_int16
		module procedure :: set_int16_from_array
		module procedure :: set_int16_from_iterable
	end interface

contains

	function set_int16_from_array(values) result(this)

		integer(i2), intent(in) :: values(:)

		type(set_int16) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_int16_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_int16) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i2))
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_int16_hash(key) result(hash)
		integer(i2), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_int16_key_equal(lhs, rhs) result(equal)
		integer(i2), intent(in) :: lhs
		integer(i2), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_int16_bucket(this, hash) result(bucket)
		class(set_int16), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_int16_find_slot(this, key, hash) result(slot)
		class(set_int16), intent(in) :: this
		integer(i2), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_int16_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_int16_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_int16_contains(this, key)
		class(set_int16), intent(in) :: this
		integer(i2), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_int16_hash(key)

		set_int16_contains = set_int16_find_slot(this, key, hash) /= 0
	end function

	subroutine set_int16_add(this, key)
		class(set_int16), intent(inout) :: this
		integer(i2), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_int16_hash(key)

		slot = set_int16_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_int16_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_int16_grow(this)
		end if

		slot = set_int16_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_int16_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_int16_free_slot(this) result(slot)
		class(set_int16), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_int16_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_int16_remove(this, key)
		class(set_int16), intent(inout) :: this
		integer(i2), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_int16_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_int16_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_int16_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_int16_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_int16_release(this, slot)
		class(set_int16), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_int16_clear(this)
		class(set_int16), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_int16_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_int16_size(this)
		class(set_int16), intent(in) :: this

		set_int16_size = this%used
	end function

	pure logical function set_int16_is_empty(this)
		class(set_int16), intent(in) :: this

		set_int16_is_empty = this%used == 0
	end function

	pure integer function set_int16_capacity(this)
		class(set_int16), intent(in) :: this

		if (allocated(this%items)) then
			set_int16_capacity = size(this%items)
		else
			set_int16_capacity = 0
		end if
	end function

	subroutine set_int16_allocate(this, capacity)
		class(set_int16), intent(inout) :: this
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

	subroutine set_int16_grow(this)
		class(set_int16), intent(inout) :: this
!private
		type(set_int16_item), allocatable :: old(:)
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

			bucket = set_int16_bucket(this, this%items(i)%hash)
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

	function set_int16_get_iterator(this) result(it)
		class(set_int16), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_int16_iterator :: it)
		select type(it)
		type is (set_int16_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_int16_iterator_move_next(this)
		class(set_int16_iterator), target, intent(inout) :: this
!private
		set_int16_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_int16_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_int16_iterator_reset(this)
		class(set_int16_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_int16_iterator_assign(lhs, rhs)
		class(set_int16_iterator), intent(out) :: lhs
		type(set_int16_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_int16_iterator_finalize(this)
		type(set_int16_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_int16_finalize(this)
		type(set_int16), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_int16_release(this, i)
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

module collections_set_int32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_int32_item
		integer(i4) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_int32_iterator
	private
		class(set_int32), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_int32_iterator_move_next
		procedure, pass(this), public :: reset => set_int32_iterator_reset
		procedure, pass(lhs), private :: assign => set_int32_iterator_assign
		generic :: assignment(=) => assign
		final :: set_int32_iterator_finalize
	end type

	type, extends(iterable), public :: set_int32
	private
		type(set_int32_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_int32_add
		procedure, pass(this), public :: remove => set_int32_remove
		procedure, pass(this), public :: contains => set_int32_contains
		procedure, pass(this), public :: clear => set_int32_clear
		procedure, pass(this), public :: size => set_int32_size
		procedure, pass(this), public :: is_empty => set_int32_is_empty
		procedure, pass(this), public :: capacity => set_int32_capacity
		procedure, pass(this), public :: get_iterator => set_int32_get_iterator
		final :: set_int32_finalize
	end type

	interface add
		module procedure :: set_int32_add
	end interface

	interface remove
		module procedure :: set_int32_remove
	end interface

	interface contains
		module procedure :: set_int32_contains
	end interface

	interface clear
		module procedure :: set_int32_clear
	end interface

	interface size
		module procedure :: set_int32_size
	end interface

	interface is_empty
		module procedure :: set_int32_is_empty
	end interface

	interface capacity
		module procedure :: set_int32_capacity
	end interface

	interface get_iterator
		module procedure :: set_int32_get_iterator
	end interface

	interface set_int32
		module procedure :: set_int32_from_array
		module procedure :: set_int32_from_iterable
	end interface

contains

	function set_int32_from_array(values) result(this)

		integer(i4), intent(in) :: values(:)

		type(set_int32) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_int32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_int32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i4))
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_int32_hash(key) result(hash)
		integer(i4), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_int32_key_equal(lhs, rhs) result(equal)
		integer(i4), intent(in) :: lhs
		integer(i4), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_int32_bucket(this, hash) result(bucket)
		class(set_int32), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_int32_find_slot(this, key, hash) result(slot)
		class(set_int32), intent(in) :: this
		integer(i4), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_int32_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_int32_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_int32_contains(this, key)
		class(set_int32), intent(in) :: this
		integer(i4), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_int32_hash(key)

		set_int32_contains = set_int32_find_slot(this, key, hash) /= 0
	end function

	subroutine set_int32_add(this, key)
		class(set_int32), intent(inout) :: this
		integer(i4), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_int32_hash(key)

		slot = set_int32_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_int32_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_int32_grow(this)
		end if

		slot = set_int32_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_int32_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_int32_free_slot(this) result(slot)
		class(set_int32), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_int32_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_int32_remove(this, key)
		class(set_int32), intent(inout) :: this
		integer(i4), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_int32_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_int32_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_int32_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_int32_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_int32_release(this, slot)
		class(set_int32), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_int32_clear(this)
		class(set_int32), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_int32_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_int32_size(this)
		class(set_int32), intent(in) :: this

		set_int32_size = this%used
	end function

	pure logical function set_int32_is_empty(this)
		class(set_int32), intent(in) :: this

		set_int32_is_empty = this%used == 0
	end function

	pure integer function set_int32_capacity(this)
		class(set_int32), intent(in) :: this

		if (allocated(this%items)) then
			set_int32_capacity = size(this%items)
		else
			set_int32_capacity = 0
		end if
	end function

	subroutine set_int32_allocate(this, capacity)
		class(set_int32), intent(inout) :: this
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

	subroutine set_int32_grow(this)
		class(set_int32), intent(inout) :: this
!private
		type(set_int32_item), allocatable :: old(:)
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

			bucket = set_int32_bucket(this, this%items(i)%hash)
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

	function set_int32_get_iterator(this) result(it)
		class(set_int32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_int32_iterator :: it)
		select type(it)
		type is (set_int32_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_int32_iterator_move_next(this)
		class(set_int32_iterator), target, intent(inout) :: this
!private
		set_int32_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_int32_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_int32_iterator_reset(this)
		class(set_int32_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_int32_iterator_assign(lhs, rhs)
		class(set_int32_iterator), intent(out) :: lhs
		type(set_int32_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_int32_iterator_finalize(this)
		type(set_int32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_int32_finalize(this)
		type(set_int32), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_int32_release(this, i)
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

module collections_set_int64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_int64_item
		integer(i8) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_int64_iterator
	private
		class(set_int64), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_int64_iterator_move_next
		procedure, pass(this), public :: reset => set_int64_iterator_reset
		procedure, pass(lhs), private :: assign => set_int64_iterator_assign
		generic :: assignment(=) => assign
		final :: set_int64_iterator_finalize
	end type

	type, extends(iterable), public :: set_int64
	private
		type(set_int64_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_int64_add
		procedure, pass(this), public :: remove => set_int64_remove
		procedure, pass(this), public :: contains => set_int64_contains
		procedure, pass(this), public :: clear => set_int64_clear
		procedure, pass(this), public :: size => set_int64_size
		procedure, pass(this), public :: is_empty => set_int64_is_empty
		procedure, pass(this), public :: capacity => set_int64_capacity
		procedure, pass(this), public :: get_iterator => set_int64_get_iterator
		final :: set_int64_finalize
	end type

	interface add
		module procedure :: set_int64_add
	end interface

	interface remove
		module procedure :: set_int64_remove
	end interface

	interface contains
		module procedure :: set_int64_contains
	end interface

	interface clear
		module procedure :: set_int64_clear
	end interface

	interface size
		module procedure :: set_int64_size
	end interface

	interface is_empty
		module procedure :: set_int64_is_empty
	end interface

	interface capacity
		module procedure :: set_int64_capacity
	end interface

	interface get_iterator
		module procedure :: set_int64_get_iterator
	end interface

	interface set_int64
		module procedure :: set_int64_from_array
		module procedure :: set_int64_from_iterable
	end interface

contains

	function set_int64_from_array(values) result(this)

		integer(i8), intent(in) :: values(:)

		type(set_int64) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_int64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_int64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i8))
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_int64_hash(key) result(hash)
		integer(i8), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_int64_key_equal(lhs, rhs) result(equal)
		integer(i8), intent(in) :: lhs
		integer(i8), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_int64_bucket(this, hash) result(bucket)
		class(set_int64), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_int64_find_slot(this, key, hash) result(slot)
		class(set_int64), intent(in) :: this
		integer(i8), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_int64_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_int64_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_int64_contains(this, key)
		class(set_int64), intent(in) :: this
		integer(i8), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_int64_hash(key)

		set_int64_contains = set_int64_find_slot(this, key, hash) /= 0
	end function

	subroutine set_int64_add(this, key)
		class(set_int64), intent(inout) :: this
		integer(i8), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_int64_hash(key)

		slot = set_int64_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_int64_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_int64_grow(this)
		end if

		slot = set_int64_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_int64_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_int64_free_slot(this) result(slot)
		class(set_int64), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_int64_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_int64_remove(this, key)
		class(set_int64), intent(inout) :: this
		integer(i8), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_int64_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_int64_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_int64_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_int64_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_int64_release(this, slot)
		class(set_int64), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_int64_clear(this)
		class(set_int64), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_int64_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_int64_size(this)
		class(set_int64), intent(in) :: this

		set_int64_size = this%used
	end function

	pure logical function set_int64_is_empty(this)
		class(set_int64), intent(in) :: this

		set_int64_is_empty = this%used == 0
	end function

	pure integer function set_int64_capacity(this)
		class(set_int64), intent(in) :: this

		if (allocated(this%items)) then
			set_int64_capacity = size(this%items)
		else
			set_int64_capacity = 0
		end if
	end function

	subroutine set_int64_allocate(this, capacity)
		class(set_int64), intent(inout) :: this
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

	subroutine set_int64_grow(this)
		class(set_int64), intent(inout) :: this
!private
		type(set_int64_item), allocatable :: old(:)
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

			bucket = set_int64_bucket(this, this%items(i)%hash)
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

	function set_int64_get_iterator(this) result(it)
		class(set_int64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_int64_iterator :: it)
		select type(it)
		type is (set_int64_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_int64_iterator_move_next(this)
		class(set_int64_iterator), target, intent(inout) :: this
!private
		set_int64_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_int64_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_int64_iterator_reset(this)
		class(set_int64_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_int64_iterator_assign(lhs, rhs)
		class(set_int64_iterator), intent(out) :: lhs
		type(set_int64_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_int64_iterator_finalize(this)
		type(set_int64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_int64_finalize(this)
		type(set_int64), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_int64_release(this, i)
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

module collections_set_real32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_real32_item
		real(r4) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_real32_iterator
	private
		class(set_real32), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_real32_iterator_move_next
		procedure, pass(this), public :: reset => set_real32_iterator_reset
		procedure, pass(lhs), private :: assign => set_real32_iterator_assign
		generic :: assignment(=) => assign
		final :: set_real32_iterator_finalize
	end type

	type, extends(iterable), public :: set_real32
	private
		type(set_real32_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_real32_add
		procedure, pass(this), public :: remove => set_real32_remove
		procedure, pass(this), public :: contains => set_real32_contains
		procedure, pass(this), public :: clear => set_real32_clear
		procedure, pass(this), public :: size => set_real32_size
		procedure, pass(this), public :: is_empty => set_real32_is_empty
		procedure, pass(this), public :: capacity => set_real32_capacity
		procedure, pass(this), public :: get_iterator => set_real32_get_iterator
		final :: set_real32_finalize
	end type

	interface add
		module procedure :: set_real32_add
	end interface

	interface remove
		module procedure :: set_real32_remove
	end interface

	interface contains
		module procedure :: set_real32_contains
	end interface

	interface clear
		module procedure :: set_real32_clear
	end interface

	interface size
		module procedure :: set_real32_size
	end interface

	interface is_empty
		module procedure :: set_real32_is_empty
	end interface

	interface capacity
		module procedure :: set_real32_capacity
	end interface

	interface get_iterator
		module procedure :: set_real32_get_iterator
	end interface

	interface set_real32
		module procedure :: set_real32_from_array
		module procedure :: set_real32_from_iterable
	end interface

contains

	function set_real32_from_array(values) result(this)

		real(r4), intent(in) :: values(:)

		type(set_real32) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_real32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_real32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r4))
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_real32_hash(key) result(hash)
		real(r4), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_real32_key_equal(lhs, rhs) result(equal)
		real(r4), intent(in) :: lhs
		real(r4), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_real32_bucket(this, hash) result(bucket)
		class(set_real32), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_real32_find_slot(this, key, hash) result(slot)
		class(set_real32), intent(in) :: this
		real(r4), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_real32_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_real32_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_real32_contains(this, key)
		class(set_real32), intent(in) :: this
		real(r4), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_real32_hash(key)

		set_real32_contains = set_real32_find_slot(this, key, hash) /= 0
	end function

	subroutine set_real32_add(this, key)
		class(set_real32), intent(inout) :: this
		real(r4), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_real32_hash(key)

		slot = set_real32_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_real32_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_real32_grow(this)
		end if

		slot = set_real32_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_real32_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_real32_free_slot(this) result(slot)
		class(set_real32), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_real32_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_real32_remove(this, key)
		class(set_real32), intent(inout) :: this
		real(r4), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_real32_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_real32_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_real32_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_real32_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_real32_release(this, slot)
		class(set_real32), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_real32_clear(this)
		class(set_real32), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_real32_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_real32_size(this)
		class(set_real32), intent(in) :: this

		set_real32_size = this%used
	end function

	pure logical function set_real32_is_empty(this)
		class(set_real32), intent(in) :: this

		set_real32_is_empty = this%used == 0
	end function

	pure integer function set_real32_capacity(this)
		class(set_real32), intent(in) :: this

		if (allocated(this%items)) then
			set_real32_capacity = size(this%items)
		else
			set_real32_capacity = 0
		end if
	end function

	subroutine set_real32_allocate(this, capacity)
		class(set_real32), intent(inout) :: this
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

	subroutine set_real32_grow(this)
		class(set_real32), intent(inout) :: this
!private
		type(set_real32_item), allocatable :: old(:)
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

			bucket = set_real32_bucket(this, this%items(i)%hash)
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

	function set_real32_get_iterator(this) result(it)
		class(set_real32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_real32_iterator :: it)
		select type(it)
		type is (set_real32_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_real32_iterator_move_next(this)
		class(set_real32_iterator), target, intent(inout) :: this
!private
		set_real32_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_real32_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_real32_iterator_reset(this)
		class(set_real32_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_real32_iterator_assign(lhs, rhs)
		class(set_real32_iterator), intent(out) :: lhs
		type(set_real32_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_real32_iterator_finalize(this)
		type(set_real32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_real32_finalize(this)
		type(set_real32), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_real32_release(this, i)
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

module collections_set_real64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_real64_item
		real(r8) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_real64_iterator
	private
		class(set_real64), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_real64_iterator_move_next
		procedure, pass(this), public :: reset => set_real64_iterator_reset
		procedure, pass(lhs), private :: assign => set_real64_iterator_assign
		generic :: assignment(=) => assign
		final :: set_real64_iterator_finalize
	end type

	type, extends(iterable), public :: set_real64
	private
		type(set_real64_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_real64_add
		procedure, pass(this), public :: remove => set_real64_remove
		procedure, pass(this), public :: contains => set_real64_contains
		procedure, pass(this), public :: clear => set_real64_clear
		procedure, pass(this), public :: size => set_real64_size
		procedure, pass(this), public :: is_empty => set_real64_is_empty
		procedure, pass(this), public :: capacity => set_real64_capacity
		procedure, pass(this), public :: get_iterator => set_real64_get_iterator
		final :: set_real64_finalize
	end type

	interface add
		module procedure :: set_real64_add
	end interface

	interface remove
		module procedure :: set_real64_remove
	end interface

	interface contains
		module procedure :: set_real64_contains
	end interface

	interface clear
		module procedure :: set_real64_clear
	end interface

	interface size
		module procedure :: set_real64_size
	end interface

	interface is_empty
		module procedure :: set_real64_is_empty
	end interface

	interface capacity
		module procedure :: set_real64_capacity
	end interface

	interface get_iterator
		module procedure :: set_real64_get_iterator
	end interface

	interface set_real64
		module procedure :: set_real64_from_array
		module procedure :: set_real64_from_iterable
	end interface

contains

	function set_real64_from_array(values) result(this)

		real(r8), intent(in) :: values(:)

		type(set_real64) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_real64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_real64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r8))
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_real64_hash(key) result(hash)
		real(r8), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_real64_key_equal(lhs, rhs) result(equal)
		real(r8), intent(in) :: lhs
		real(r8), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_real64_bucket(this, hash) result(bucket)
		class(set_real64), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_real64_find_slot(this, key, hash) result(slot)
		class(set_real64), intent(in) :: this
		real(r8), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_real64_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_real64_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_real64_contains(this, key)
		class(set_real64), intent(in) :: this
		real(r8), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_real64_hash(key)

		set_real64_contains = set_real64_find_slot(this, key, hash) /= 0
	end function

	subroutine set_real64_add(this, key)
		class(set_real64), intent(inout) :: this
		real(r8), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_real64_hash(key)

		slot = set_real64_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_real64_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_real64_grow(this)
		end if

		slot = set_real64_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_real64_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_real64_free_slot(this) result(slot)
		class(set_real64), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_real64_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_real64_remove(this, key)
		class(set_real64), intent(inout) :: this
		real(r8), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_real64_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_real64_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_real64_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_real64_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_real64_release(this, slot)
		class(set_real64), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_real64_clear(this)
		class(set_real64), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_real64_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_real64_size(this)
		class(set_real64), intent(in) :: this

		set_real64_size = this%used
	end function

	pure logical function set_real64_is_empty(this)
		class(set_real64), intent(in) :: this

		set_real64_is_empty = this%used == 0
	end function

	pure integer function set_real64_capacity(this)
		class(set_real64), intent(in) :: this

		if (allocated(this%items)) then
			set_real64_capacity = size(this%items)
		else
			set_real64_capacity = 0
		end if
	end function

	subroutine set_real64_allocate(this, capacity)
		class(set_real64), intent(inout) :: this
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

	subroutine set_real64_grow(this)
		class(set_real64), intent(inout) :: this
!private
		type(set_real64_item), allocatable :: old(:)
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

			bucket = set_real64_bucket(this, this%items(i)%hash)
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

	function set_real64_get_iterator(this) result(it)
		class(set_real64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_real64_iterator :: it)
		select type(it)
		type is (set_real64_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_real64_iterator_move_next(this)
		class(set_real64_iterator), target, intent(inout) :: this
!private
		set_real64_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_real64_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_real64_iterator_reset(this)
		class(set_real64_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_real64_iterator_assign(lhs, rhs)
		class(set_real64_iterator), intent(out) :: lhs
		type(set_real64_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_real64_iterator_finalize(this)
		type(set_real64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_real64_finalize(this)
		type(set_real64), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_real64_release(this, i)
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

#ifdef _R16

module collections_set_real128
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_real128_item
		real(r16) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_real128_iterator
	private
		class(set_real128), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_real128_iterator_move_next
		procedure, pass(this), public :: reset => set_real128_iterator_reset
		procedure, pass(lhs), private :: assign => set_real128_iterator_assign
		generic :: assignment(=) => assign
		final :: set_real128_iterator_finalize
	end type

	type, extends(iterable), public :: set_real128
	private
		type(set_real128_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_real128_add
		procedure, pass(this), public :: remove => set_real128_remove
		procedure, pass(this), public :: contains => set_real128_contains
		procedure, pass(this), public :: clear => set_real128_clear
		procedure, pass(this), public :: size => set_real128_size
		procedure, pass(this), public :: is_empty => set_real128_is_empty
		procedure, pass(this), public :: capacity => set_real128_capacity
		procedure, pass(this), public :: get_iterator => set_real128_get_iterator
		final :: set_real128_finalize
	end type

	interface add
		module procedure :: set_real128_add
	end interface

	interface remove
		module procedure :: set_real128_remove
	end interface

	interface contains
		module procedure :: set_real128_contains
	end interface

	interface clear
		module procedure :: set_real128_clear
	end interface

	interface size
		module procedure :: set_real128_size
	end interface

	interface is_empty
		module procedure :: set_real128_is_empty
	end interface

	interface capacity
		module procedure :: set_real128_capacity
	end interface

	interface get_iterator
		module procedure :: set_real128_get_iterator
	end interface

	interface set_real128
		module procedure :: set_real128_from_array
		module procedure :: set_real128_from_iterable
	end interface

contains

	function set_real128_from_array(values) result(this)

		real(r16), intent(in) :: values(:)

		type(set_real128) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_real128_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_real128) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r16))
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_real128_hash(key) result(hash)
		real(r16), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_real128_key_equal(lhs, rhs) result(equal)
		real(r16), intent(in) :: lhs
		real(r16), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_real128_bucket(this, hash) result(bucket)
		class(set_real128), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_real128_find_slot(this, key, hash) result(slot)
		class(set_real128), intent(in) :: this
		real(r16), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_real128_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_real128_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_real128_contains(this, key)
		class(set_real128), intent(in) :: this
		real(r16), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_real128_hash(key)

		set_real128_contains = set_real128_find_slot(this, key, hash) /= 0
	end function

	subroutine set_real128_add(this, key)
		class(set_real128), intent(inout) :: this
		real(r16), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_real128_hash(key)

		slot = set_real128_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_real128_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_real128_grow(this)
		end if

		slot = set_real128_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_real128_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_real128_free_slot(this) result(slot)
		class(set_real128), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_real128_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_real128_remove(this, key)
		class(set_real128), intent(inout) :: this
		real(r16), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_real128_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_real128_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_real128_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_real128_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_real128_release(this, slot)
		class(set_real128), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_real128_clear(this)
		class(set_real128), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_real128_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_real128_size(this)
		class(set_real128), intent(in) :: this

		set_real128_size = this%used
	end function

	pure logical function set_real128_is_empty(this)
		class(set_real128), intent(in) :: this

		set_real128_is_empty = this%used == 0
	end function

	pure integer function set_real128_capacity(this)
		class(set_real128), intent(in) :: this

		if (allocated(this%items)) then
			set_real128_capacity = size(this%items)
		else
			set_real128_capacity = 0
		end if
	end function

	subroutine set_real128_allocate(this, capacity)
		class(set_real128), intent(inout) :: this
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

	subroutine set_real128_grow(this)
		class(set_real128), intent(inout) :: this
!private
		type(set_real128_item), allocatable :: old(:)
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

			bucket = set_real128_bucket(this, this%items(i)%hash)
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

	function set_real128_get_iterator(this) result(it)
		class(set_real128), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_real128_iterator :: it)
		select type(it)
		type is (set_real128_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_real128_iterator_move_next(this)
		class(set_real128_iterator), target, intent(inout) :: this
!private
		set_real128_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_real128_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_real128_iterator_reset(this)
		class(set_real128_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_real128_iterator_assign(lhs, rhs)
		class(set_real128_iterator), intent(out) :: lhs
		type(set_real128_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_real128_iterator_finalize(this)
		type(set_real128_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_real128_finalize(this)
		type(set_real128), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_real128_release(this, i)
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

#endif

module collections_set_complex32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_complex32_item
		complex(r4) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_complex32_iterator
	private
		class(set_complex32), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_complex32_iterator_move_next
		procedure, pass(this), public :: reset => set_complex32_iterator_reset
		procedure, pass(lhs), private :: assign => set_complex32_iterator_assign
		generic :: assignment(=) => assign
		final :: set_complex32_iterator_finalize
	end type

	type, extends(iterable), public :: set_complex32
	private
		type(set_complex32_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_complex32_add
		procedure, pass(this), public :: remove => set_complex32_remove
		procedure, pass(this), public :: contains => set_complex32_contains
		procedure, pass(this), public :: clear => set_complex32_clear
		procedure, pass(this), public :: size => set_complex32_size
		procedure, pass(this), public :: is_empty => set_complex32_is_empty
		procedure, pass(this), public :: capacity => set_complex32_capacity
		procedure, pass(this), public :: get_iterator => set_complex32_get_iterator
		final :: set_complex32_finalize
	end type

	interface add
		module procedure :: set_complex32_add
	end interface

	interface remove
		module procedure :: set_complex32_remove
	end interface

	interface contains
		module procedure :: set_complex32_contains
	end interface

	interface clear
		module procedure :: set_complex32_clear
	end interface

	interface size
		module procedure :: set_complex32_size
	end interface

	interface is_empty
		module procedure :: set_complex32_is_empty
	end interface

	interface capacity
		module procedure :: set_complex32_capacity
	end interface

	interface get_iterator
		module procedure :: set_complex32_get_iterator
	end interface

	interface set_complex32
		module procedure :: set_complex32_from_array
		module procedure :: set_complex32_from_iterable
	end interface

contains

	function set_complex32_from_array(values) result(this)

		complex(r4), intent(in) :: values(:)

		type(set_complex32) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_complex32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_complex32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r4))
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_complex32_hash(key) result(hash)
		complex(r4), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_complex32_key_equal(lhs, rhs) result(equal)
		complex(r4), intent(in) :: lhs
		complex(r4), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_complex32_bucket(this, hash) result(bucket)
		class(set_complex32), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_complex32_find_slot(this, key, hash) result(slot)
		class(set_complex32), intent(in) :: this
		complex(r4), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_complex32_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_complex32_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_complex32_contains(this, key)
		class(set_complex32), intent(in) :: this
		complex(r4), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_complex32_hash(key)

		set_complex32_contains = set_complex32_find_slot(this, key, hash) /= 0
	end function

	subroutine set_complex32_add(this, key)
		class(set_complex32), intent(inout) :: this
		complex(r4), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_complex32_hash(key)

		slot = set_complex32_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_complex32_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_complex32_grow(this)
		end if

		slot = set_complex32_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_complex32_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_complex32_free_slot(this) result(slot)
		class(set_complex32), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_complex32_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_complex32_remove(this, key)
		class(set_complex32), intent(inout) :: this
		complex(r4), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_complex32_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_complex32_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_complex32_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_complex32_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_complex32_release(this, slot)
		class(set_complex32), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_complex32_clear(this)
		class(set_complex32), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_complex32_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_complex32_size(this)
		class(set_complex32), intent(in) :: this

		set_complex32_size = this%used
	end function

	pure logical function set_complex32_is_empty(this)
		class(set_complex32), intent(in) :: this

		set_complex32_is_empty = this%used == 0
	end function

	pure integer function set_complex32_capacity(this)
		class(set_complex32), intent(in) :: this

		if (allocated(this%items)) then
			set_complex32_capacity = size(this%items)
		else
			set_complex32_capacity = 0
		end if
	end function

	subroutine set_complex32_allocate(this, capacity)
		class(set_complex32), intent(inout) :: this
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

	subroutine set_complex32_grow(this)
		class(set_complex32), intent(inout) :: this
!private
		type(set_complex32_item), allocatable :: old(:)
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

			bucket = set_complex32_bucket(this, this%items(i)%hash)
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

	function set_complex32_get_iterator(this) result(it)
		class(set_complex32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_complex32_iterator :: it)
		select type(it)
		type is (set_complex32_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_complex32_iterator_move_next(this)
		class(set_complex32_iterator), target, intent(inout) :: this
!private
		set_complex32_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_complex32_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_complex32_iterator_reset(this)
		class(set_complex32_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_complex32_iterator_assign(lhs, rhs)
		class(set_complex32_iterator), intent(out) :: lhs
		type(set_complex32_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_complex32_iterator_finalize(this)
		type(set_complex32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_complex32_finalize(this)
		type(set_complex32), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_complex32_release(this, i)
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

module collections_set_complex64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_complex64_item
		complex(r8) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_complex64_iterator
	private
		class(set_complex64), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_complex64_iterator_move_next
		procedure, pass(this), public :: reset => set_complex64_iterator_reset
		procedure, pass(lhs), private :: assign => set_complex64_iterator_assign
		generic :: assignment(=) => assign
		final :: set_complex64_iterator_finalize
	end type

	type, extends(iterable), public :: set_complex64
	private
		type(set_complex64_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_complex64_add
		procedure, pass(this), public :: remove => set_complex64_remove
		procedure, pass(this), public :: contains => set_complex64_contains
		procedure, pass(this), public :: clear => set_complex64_clear
		procedure, pass(this), public :: size => set_complex64_size
		procedure, pass(this), public :: is_empty => set_complex64_is_empty
		procedure, pass(this), public :: capacity => set_complex64_capacity
		procedure, pass(this), public :: get_iterator => set_complex64_get_iterator
		final :: set_complex64_finalize
	end type

	interface add
		module procedure :: set_complex64_add
	end interface

	interface remove
		module procedure :: set_complex64_remove
	end interface

	interface contains
		module procedure :: set_complex64_contains
	end interface

	interface clear
		module procedure :: set_complex64_clear
	end interface

	interface size
		module procedure :: set_complex64_size
	end interface

	interface is_empty
		module procedure :: set_complex64_is_empty
	end interface

	interface capacity
		module procedure :: set_complex64_capacity
	end interface

	interface get_iterator
		module procedure :: set_complex64_get_iterator
	end interface

	interface set_complex64
		module procedure :: set_complex64_from_array
		module procedure :: set_complex64_from_iterable
	end interface

contains

	function set_complex64_from_array(values) result(this)

		complex(r8), intent(in) :: values(:)

		type(set_complex64) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_complex64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_complex64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r8))
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_complex64_hash(key) result(hash)
		complex(r8), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_complex64_key_equal(lhs, rhs) result(equal)
		complex(r8), intent(in) :: lhs
		complex(r8), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_complex64_bucket(this, hash) result(bucket)
		class(set_complex64), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_complex64_find_slot(this, key, hash) result(slot)
		class(set_complex64), intent(in) :: this
		complex(r8), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_complex64_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_complex64_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_complex64_contains(this, key)
		class(set_complex64), intent(in) :: this
		complex(r8), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_complex64_hash(key)

		set_complex64_contains = set_complex64_find_slot(this, key, hash) /= 0
	end function

	subroutine set_complex64_add(this, key)
		class(set_complex64), intent(inout) :: this
		complex(r8), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_complex64_hash(key)

		slot = set_complex64_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_complex64_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_complex64_grow(this)
		end if

		slot = set_complex64_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_complex64_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_complex64_free_slot(this) result(slot)
		class(set_complex64), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_complex64_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_complex64_remove(this, key)
		class(set_complex64), intent(inout) :: this
		complex(r8), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_complex64_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_complex64_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_complex64_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_complex64_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_complex64_release(this, slot)
		class(set_complex64), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_complex64_clear(this)
		class(set_complex64), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_complex64_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_complex64_size(this)
		class(set_complex64), intent(in) :: this

		set_complex64_size = this%used
	end function

	pure logical function set_complex64_is_empty(this)
		class(set_complex64), intent(in) :: this

		set_complex64_is_empty = this%used == 0
	end function

	pure integer function set_complex64_capacity(this)
		class(set_complex64), intent(in) :: this

		if (allocated(this%items)) then
			set_complex64_capacity = size(this%items)
		else
			set_complex64_capacity = 0
		end if
	end function

	subroutine set_complex64_allocate(this, capacity)
		class(set_complex64), intent(inout) :: this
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

	subroutine set_complex64_grow(this)
		class(set_complex64), intent(inout) :: this
!private
		type(set_complex64_item), allocatable :: old(:)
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

			bucket = set_complex64_bucket(this, this%items(i)%hash)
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

	function set_complex64_get_iterator(this) result(it)
		class(set_complex64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_complex64_iterator :: it)
		select type(it)
		type is (set_complex64_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_complex64_iterator_move_next(this)
		class(set_complex64_iterator), target, intent(inout) :: this
!private
		set_complex64_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_complex64_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_complex64_iterator_reset(this)
		class(set_complex64_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_complex64_iterator_assign(lhs, rhs)
		class(set_complex64_iterator), intent(out) :: lhs
		type(set_complex64_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_complex64_iterator_finalize(this)
		type(set_complex64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_complex64_finalize(this)
		type(set_complex64), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_complex64_release(this, i)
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

#ifdef _R16

module collections_set_complex128
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_complex128_item
		complex(r16) :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_complex128_iterator
	private
		class(set_complex128), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_complex128_iterator_move_next
		procedure, pass(this), public :: reset => set_complex128_iterator_reset
		procedure, pass(lhs), private :: assign => set_complex128_iterator_assign
		generic :: assignment(=) => assign
		final :: set_complex128_iterator_finalize
	end type

	type, extends(iterable), public :: set_complex128
	private
		type(set_complex128_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_complex128_add
		procedure, pass(this), public :: remove => set_complex128_remove
		procedure, pass(this), public :: contains => set_complex128_contains
		procedure, pass(this), public :: clear => set_complex128_clear
		procedure, pass(this), public :: size => set_complex128_size
		procedure, pass(this), public :: is_empty => set_complex128_is_empty
		procedure, pass(this), public :: capacity => set_complex128_capacity
		procedure, pass(this), public :: get_iterator => set_complex128_get_iterator
		final :: set_complex128_finalize
	end type

	interface add
		module procedure :: set_complex128_add
	end interface

	interface remove
		module procedure :: set_complex128_remove
	end interface

	interface contains
		module procedure :: set_complex128_contains
	end interface

	interface clear
		module procedure :: set_complex128_clear
	end interface

	interface size
		module procedure :: set_complex128_size
	end interface

	interface is_empty
		module procedure :: set_complex128_is_empty
	end interface

	interface capacity
		module procedure :: set_complex128_capacity
	end interface

	interface get_iterator
		module procedure :: set_complex128_get_iterator
	end interface

	interface set_complex128
		module procedure :: set_complex128_from_array
		module procedure :: set_complex128_from_iterable
	end interface

contains

	function set_complex128_from_array(values) result(this)

		complex(r16), intent(in) :: values(:)

		type(set_complex128) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_complex128_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_complex128) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r16))
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_complex128_hash(key) result(hash)
		complex(r16), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_complex128_key_equal(lhs, rhs) result(equal)
		complex(r16), intent(in) :: lhs
		complex(r16), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_complex128_bucket(this, hash) result(bucket)
		class(set_complex128), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_complex128_find_slot(this, key, hash) result(slot)
		class(set_complex128), intent(in) :: this
		complex(r16), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_complex128_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_complex128_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_complex128_contains(this, key)
		class(set_complex128), intent(in) :: this
		complex(r16), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_complex128_hash(key)

		set_complex128_contains = set_complex128_find_slot(this, key, hash) /= 0
	end function

	subroutine set_complex128_add(this, key)
		class(set_complex128), intent(inout) :: this
		complex(r16), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_complex128_hash(key)

		slot = set_complex128_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_complex128_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_complex128_grow(this)
		end if

		slot = set_complex128_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_complex128_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_complex128_free_slot(this) result(slot)
		class(set_complex128), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_complex128_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_complex128_remove(this, key)
		class(set_complex128), intent(inout) :: this
		complex(r16), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_complex128_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_complex128_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_complex128_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_complex128_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_complex128_release(this, slot)
		class(set_complex128), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_complex128_clear(this)
		class(set_complex128), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_complex128_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_complex128_size(this)
		class(set_complex128), intent(in) :: this

		set_complex128_size = this%used
	end function

	pure logical function set_complex128_is_empty(this)
		class(set_complex128), intent(in) :: this

		set_complex128_is_empty = this%used == 0
	end function

	pure integer function set_complex128_capacity(this)
		class(set_complex128), intent(in) :: this

		if (allocated(this%items)) then
			set_complex128_capacity = size(this%items)
		else
			set_complex128_capacity = 0
		end if
	end function

	subroutine set_complex128_allocate(this, capacity)
		class(set_complex128), intent(inout) :: this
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

	subroutine set_complex128_grow(this)
		class(set_complex128), intent(inout) :: this
!private
		type(set_complex128_item), allocatable :: old(:)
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

			bucket = set_complex128_bucket(this, this%items(i)%hash)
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

	function set_complex128_get_iterator(this) result(it)
		class(set_complex128), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_complex128_iterator :: it)
		select type(it)
		type is (set_complex128_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_complex128_iterator_move_next(this)
		class(set_complex128_iterator), target, intent(inout) :: this
!private
		set_complex128_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_complex128_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_complex128_iterator_reset(this)
		class(set_complex128_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_complex128_iterator_assign(lhs, rhs)
		class(set_complex128_iterator), intent(out) :: lhs
		type(set_complex128_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_complex128_iterator_finalize(this)
		type(set_complex128_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_complex128_finalize(this)
		type(set_complex128), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_complex128_release(this, i)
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

#endif

module collections_set_logical
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_logical_item
		logical :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_logical_iterator
	private
		class(set_logical), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_logical_iterator_move_next
		procedure, pass(this), public :: reset => set_logical_iterator_reset
		procedure, pass(lhs), private :: assign => set_logical_iterator_assign
		generic :: assignment(=) => assign
		final :: set_logical_iterator_finalize
	end type

	type, extends(iterable), public :: set_logical
	private
		type(set_logical_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_logical_add
		procedure, pass(this), public :: remove => set_logical_remove
		procedure, pass(this), public :: contains => set_logical_contains
		procedure, pass(this), public :: clear => set_logical_clear
		procedure, pass(this), public :: size => set_logical_size
		procedure, pass(this), public :: is_empty => set_logical_is_empty
		procedure, pass(this), public :: capacity => set_logical_capacity
		procedure, pass(this), public :: get_iterator => set_logical_get_iterator
		final :: set_logical_finalize
	end type

	interface add
		module procedure :: set_logical_add
	end interface

	interface remove
		module procedure :: set_logical_remove
	end interface

	interface contains
		module procedure :: set_logical_contains
	end interface

	interface clear
		module procedure :: set_logical_clear
	end interface

	interface size
		module procedure :: set_logical_size
	end interface

	interface is_empty
		module procedure :: set_logical_is_empty
	end interface

	interface capacity
		module procedure :: set_logical_capacity
	end interface

	interface get_iterator
		module procedure :: set_logical_get_iterator
	end interface

	interface set_logical
		module procedure :: set_logical_from_array
		module procedure :: set_logical_from_iterable
	end interface

contains

	function set_logical_from_array(values) result(this)

		logical, intent(in) :: values(:)

		type(set_logical) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_logical_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_logical) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (logical)
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_logical_hash(key) result(hash)
		logical, intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_logical_key_equal(lhs, rhs) result(equal)
		logical, intent(in) :: lhs
		logical, intent(in) :: rhs

		equal = lhs .eqv. rhs

	end function

	pure integer function set_logical_bucket(this, hash) result(bucket)
		class(set_logical), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_logical_find_slot(this, key, hash) result(slot)
		class(set_logical), intent(in) :: this
		logical, intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_logical_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_logical_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_logical_contains(this, key)
		class(set_logical), intent(in) :: this
		logical, intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_logical_hash(key)

		set_logical_contains = set_logical_find_slot(this, key, hash) /= 0
	end function

	subroutine set_logical_add(this, key)
		class(set_logical), intent(inout) :: this
		logical, intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_logical_hash(key)

		slot = set_logical_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_logical_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_logical_grow(this)
		end if

		slot = set_logical_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		this%items(slot)%key = key

		bucket = set_logical_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_logical_free_slot(this) result(slot)
		class(set_logical), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_logical_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_logical_remove(this, key)
		class(set_logical), intent(inout) :: this
		logical, intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_logical_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_logical_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_logical_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_logical_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_logical_release(this, slot)
		class(set_logical), intent(inout) :: this
		integer, intent(in) :: slot

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_logical_clear(this)
		class(set_logical), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_logical_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_logical_size(this)
		class(set_logical), intent(in) :: this

		set_logical_size = this%used
	end function

	pure logical function set_logical_is_empty(this)
		class(set_logical), intent(in) :: this

		set_logical_is_empty = this%used == 0
	end function

	pure integer function set_logical_capacity(this)
		class(set_logical), intent(in) :: this

		if (allocated(this%items)) then
			set_logical_capacity = size(this%items)
		else
			set_logical_capacity = 0
		end if
	end function

	subroutine set_logical_allocate(this, capacity)
		class(set_logical), intent(inout) :: this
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

	subroutine set_logical_grow(this)
		class(set_logical), intent(inout) :: this
!private
		type(set_logical_item), allocatable :: old(:)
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

			bucket = set_logical_bucket(this, this%items(i)%hash)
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

	function set_logical_get_iterator(this) result(it)
		class(set_logical), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_logical_iterator :: it)
		select type(it)
		type is (set_logical_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_logical_iterator_move_next(this)
		class(set_logical_iterator), target, intent(inout) :: this
!private
		set_logical_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_logical_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_logical_iterator_reset(this)
		class(set_logical_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_logical_iterator_assign(lhs, rhs)
		class(set_logical_iterator), intent(out) :: lhs
		type(set_logical_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_logical_iterator_finalize(this)
		type(set_logical_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_logical_finalize(this)
		type(set_logical), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_logical_release(this, i)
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

module collections_set_string
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_string_item
		character(:), allocatable :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_string_iterator
	private
		class(set_string), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_string_iterator_move_next
		procedure, pass(this), public :: reset => set_string_iterator_reset
		procedure, pass(lhs), private :: assign => set_string_iterator_assign
		generic :: assignment(=) => assign
		final :: set_string_iterator_finalize
	end type

	type, extends(iterable), public :: set_string
	private
		type(set_string_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_string_add
		procedure, pass(this), public :: remove => set_string_remove
		procedure, pass(this), public :: contains => set_string_contains
		procedure, pass(this), public :: clear => set_string_clear
		procedure, pass(this), public :: size => set_string_size
		procedure, pass(this), public :: is_empty => set_string_is_empty
		procedure, pass(this), public :: capacity => set_string_capacity
		procedure, pass(this), public :: get_iterator => set_string_get_iterator
		final :: set_string_finalize
	end type

	interface add
		module procedure :: set_string_add
	end interface

	interface remove
		module procedure :: set_string_remove
	end interface

	interface contains
		module procedure :: set_string_contains
	end interface

	interface clear
		module procedure :: set_string_clear
	end interface

	interface size
		module procedure :: set_string_size
	end interface

	interface is_empty
		module procedure :: set_string_is_empty
	end interface

	interface capacity
		module procedure :: set_string_capacity
	end interface

	interface get_iterator
		module procedure :: set_string_get_iterator
	end interface

	interface set_string
		module procedure :: set_string_from_array
		module procedure :: set_string_from_iterable
	end interface

contains

	function set_string_from_array(values) result(this)

		character(*), intent(in) :: values(:)

		type(set_string) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_string_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_string) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (character(*))
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_string_hash(key) result(hash)
		character(*), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_string_key_equal(lhs, rhs) result(equal)
		character(*), intent(in) :: lhs
		character(*), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_string_bucket(this, hash) result(bucket)
		class(set_string), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_string_find_slot(this, key, hash) result(slot)
		class(set_string), intent(in) :: this
		character(*), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_string_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_string_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_string_contains(this, key)
		class(set_string), intent(in) :: this
		character(*), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_string_hash(key)

		set_string_contains = set_string_find_slot(this, key, hash) /= 0
	end function

	subroutine set_string_add(this, key)
		class(set_string), intent(inout) :: this
		character(*), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_string_hash(key)

		slot = set_string_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_string_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_string_grow(this)
		end if

		slot = set_string_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		allocate(this%items(slot)%key, source=key)

		bucket = set_string_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_string_free_slot(this) result(slot)
		class(set_string), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_string_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_string_remove(this, key)
		class(set_string), intent(inout) :: this
		character(*), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_string_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_string_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_string_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_string_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_string_release(this, slot)
		class(set_string), intent(inout) :: this
		integer, intent(in) :: slot

		if (allocated(this%items(slot)%key)) then
			deallocate(this%items(slot)%key)
		end if

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_string_clear(this)
		class(set_string), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_string_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_string_size(this)
		class(set_string), intent(in) :: this

		set_string_size = this%used
	end function

	pure logical function set_string_is_empty(this)
		class(set_string), intent(in) :: this

		set_string_is_empty = this%used == 0
	end function

	pure integer function set_string_capacity(this)
		class(set_string), intent(in) :: this

		if (allocated(this%items)) then
			set_string_capacity = size(this%items)
		else
			set_string_capacity = 0
		end if
	end function

	subroutine set_string_allocate(this, capacity)
		class(set_string), intent(inout) :: this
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

	subroutine set_string_grow(this)
		class(set_string), intent(inout) :: this
!private
		type(set_string_item), allocatable :: old(:)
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

			call move_alloc(old(i)%key, this%items(i)%key)

			bucket = set_string_bucket(this, this%items(i)%hash)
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

	function set_string_get_iterator(this) result(it)
		class(set_string), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_string_iterator :: it)
		select type(it)
		type is (set_string_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_string_iterator_move_next(this)
		class(set_string_iterator), target, intent(inout) :: this
!private
		set_string_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_string_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_string_iterator_reset(this)
		class(set_string_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_string_iterator_assign(lhs, rhs)
		class(set_string_iterator), intent(out) :: lhs
		type(set_string_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_string_iterator_finalize(this)
		type(set_string_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_string_finalize(this)
		type(set_string), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_string_release(this, i)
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

module collections_set_equatable
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_equatable_item
		class(equatable), allocatable :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_equatable_iterator
	private
		class(set_equatable), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_equatable_iterator_move_next
		procedure, pass(this), public :: reset => set_equatable_iterator_reset
		procedure, pass(lhs), private :: assign => set_equatable_iterator_assign
		generic :: assignment(=) => assign
		final :: set_equatable_iterator_finalize
	end type

	type, extends(iterable), public :: set_equatable
	private
		type(set_equatable_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_equatable_add
		procedure, pass(this), public :: remove => set_equatable_remove
		procedure, pass(this), public :: contains => set_equatable_contains
		procedure, pass(this), public :: clear => set_equatable_clear
		procedure, pass(this), public :: size => set_equatable_size
		procedure, pass(this), public :: is_empty => set_equatable_is_empty
		procedure, pass(this), public :: capacity => set_equatable_capacity
		procedure, pass(this), public :: get_iterator => set_equatable_get_iterator
		final :: set_equatable_finalize
	end type

	interface add
		module procedure :: set_equatable_add
	end interface

	interface remove
		module procedure :: set_equatable_remove
	end interface

	interface contains
		module procedure :: set_equatable_contains
	end interface

	interface clear
		module procedure :: set_equatable_clear
	end interface

	interface size
		module procedure :: set_equatable_size
	end interface

	interface is_empty
		module procedure :: set_equatable_is_empty
	end interface

	interface capacity
		module procedure :: set_equatable_capacity
	end interface

	interface get_iterator
		module procedure :: set_equatable_get_iterator
	end interface

	interface set_equatable
		module procedure :: set_equatable_from_array
		module procedure :: set_equatable_from_iterable
	end interface

contains

	function set_equatable_from_array(values) result(this)

		class(equatable), intent(in) :: values(:)

		type(set_equatable) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_equatable_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_equatable) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			class is (equatable)
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_equatable_hash(key) result(hash)
		class(equatable), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_equatable_key_equal(lhs, rhs) result(equal)
		class(equatable), intent(in) :: lhs
		class(equatable), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_equatable_bucket(this, hash) result(bucket)
		class(set_equatable), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_equatable_find_slot(this, key, hash) result(slot)
		class(set_equatable), intent(in) :: this
		class(equatable), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_equatable_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_equatable_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_equatable_contains(this, key)
		class(set_equatable), intent(in) :: this
		class(equatable), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_equatable_hash(key)

		set_equatable_contains = set_equatable_find_slot(this, key, hash) /= 0
	end function

	subroutine set_equatable_add(this, key)
		class(set_equatable), intent(inout) :: this
		class(equatable), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_equatable_hash(key)

		slot = set_equatable_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_equatable_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_equatable_grow(this)
		end if

		slot = set_equatable_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		allocate(this%items(slot)%key, source=key)

		bucket = set_equatable_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_equatable_free_slot(this) result(slot)
		class(set_equatable), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_equatable_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_equatable_remove(this, key)
		class(set_equatable), intent(inout) :: this
		class(equatable), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_equatable_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_equatable_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_equatable_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_equatable_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_equatable_release(this, slot)
		class(set_equatable), intent(inout) :: this
		integer, intent(in) :: slot

		if (allocated(this%items(slot)%key)) then
			deallocate(this%items(slot)%key)
		end if

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_equatable_clear(this)
		class(set_equatable), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_equatable_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_equatable_size(this)
		class(set_equatable), intent(in) :: this

		set_equatable_size = this%used
	end function

	pure logical function set_equatable_is_empty(this)
		class(set_equatable), intent(in) :: this

		set_equatable_is_empty = this%used == 0
	end function

	pure integer function set_equatable_capacity(this)
		class(set_equatable), intent(in) :: this

		if (allocated(this%items)) then
			set_equatable_capacity = size(this%items)
		else
			set_equatable_capacity = 0
		end if
	end function

	subroutine set_equatable_allocate(this, capacity)
		class(set_equatable), intent(inout) :: this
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

	subroutine set_equatable_grow(this)
		class(set_equatable), intent(inout) :: this
!private
		type(set_equatable_item), allocatable :: old(:)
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

			call move_alloc(old(i)%key, this%items(i)%key)

			bucket = set_equatable_bucket(this, this%items(i)%hash)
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

	function set_equatable_get_iterator(this) result(it)
		class(set_equatable), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_equatable_iterator :: it)
		select type(it)
		type is (set_equatable_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_equatable_iterator_move_next(this)
		class(set_equatable_iterator), target, intent(inout) :: this
!private
		set_equatable_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_equatable_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_equatable_iterator_reset(this)
		class(set_equatable_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_equatable_iterator_assign(lhs, rhs)
		class(set_equatable_iterator), intent(out) :: lhs
		type(set_equatable_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_equatable_iterator_finalize(this)
		type(set_equatable_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_equatable_finalize(this)
		type(set_equatable), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_equatable_release(this, i)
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

module collections_set_object
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_object_item
		class(object), allocatable :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_object_iterator
	private
		class(set_object), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_object_iterator_move_next
		procedure, pass(this), public :: reset => set_object_iterator_reset
		procedure, pass(lhs), private :: assign => set_object_iterator_assign
		generic :: assignment(=) => assign
		final :: set_object_iterator_finalize
	end type

	type, extends(iterable), public :: set_object
	private
		type(set_object_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_object_add
		procedure, pass(this), public :: remove => set_object_remove
		procedure, pass(this), public :: contains => set_object_contains
		procedure, pass(this), public :: clear => set_object_clear
		procedure, pass(this), public :: size => set_object_size
		procedure, pass(this), public :: is_empty => set_object_is_empty
		procedure, pass(this), public :: capacity => set_object_capacity
		procedure, pass(this), public :: get_iterator => set_object_get_iterator
		final :: set_object_finalize
	end type

	interface add
		module procedure :: set_object_add
	end interface

	interface remove
		module procedure :: set_object_remove
	end interface

	interface contains
		module procedure :: set_object_contains
	end interface

	interface clear
		module procedure :: set_object_clear
	end interface

	interface size
		module procedure :: set_object_size
	end interface

	interface is_empty
		module procedure :: set_object_is_empty
	end interface

	interface capacity
		module procedure :: set_object_capacity
	end interface

	interface get_iterator
		module procedure :: set_object_get_iterator
	end interface

	interface set_object
		module procedure :: set_object_from_array
		module procedure :: set_object_from_iterable
	end interface

contains

	function set_object_from_array(values) result(this)

		class(object), intent(in) :: values(:)

		type(set_object) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_object_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_object) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			class is (object)
				call this%add(value)
			class default
				error stop "SET_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	function set_object_hash(key) result(hash)
		class(object), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		hash = key%get_hash()

	end function

	logical function set_object_key_equal(lhs, rhs) result(equal)
		class(object), intent(in) :: lhs
		class(object), intent(in) :: rhs

		equal = lhs == rhs

	end function

	pure integer function set_object_bucket(this, hash) result(bucket)
		class(set_object), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_object_find_slot(this, key, hash) result(slot)
		class(set_object), intent(in) :: this
		class(object), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_object_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_object_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_object_contains(this, key)
		class(set_object), intent(in) :: this
		class(object), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_object_hash(key)

		set_object_contains = set_object_find_slot(this, key, hash) /= 0
	end function

	subroutine set_object_add(this, key)
		class(set_object), intent(inout) :: this
		class(object), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_object_hash(key)

		slot = set_object_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_object_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_object_grow(this)
		end if

		slot = set_object_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		allocate(this%items(slot)%key, source=key)

		bucket = set_object_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_object_free_slot(this) result(slot)
		class(set_object), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_object_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_object_remove(this, key)
		class(set_object), intent(inout) :: this
		class(object), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_object_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_object_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_object_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_object_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_object_release(this, slot)
		class(set_object), intent(inout) :: this
		integer, intent(in) :: slot

		if (allocated(this%items(slot)%key)) then
			deallocate(this%items(slot)%key)
		end if

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_object_clear(this)
		class(set_object), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_object_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_object_size(this)
		class(set_object), intent(in) :: this

		set_object_size = this%used
	end function

	pure logical function set_object_is_empty(this)
		class(set_object), intent(in) :: this

		set_object_is_empty = this%used == 0
	end function

	pure integer function set_object_capacity(this)
		class(set_object), intent(in) :: this

		if (allocated(this%items)) then
			set_object_capacity = size(this%items)
		else
			set_object_capacity = 0
		end if
	end function

	subroutine set_object_allocate(this, capacity)
		class(set_object), intent(inout) :: this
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

	subroutine set_object_grow(this)
		class(set_object), intent(inout) :: this
!private
		type(set_object_item), allocatable :: old(:)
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

			call move_alloc(old(i)%key, this%items(i)%key)

			bucket = set_object_bucket(this, this%items(i)%hash)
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

	function set_object_get_iterator(this) result(it)
		class(set_object), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_object_iterator :: it)
		select type(it)
		type is (set_object_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_object_iterator_move_next(this)
		class(set_object_iterator), target, intent(inout) :: this
!private
		set_object_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_object_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_object_iterator_reset(this)
		class(set_object_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_object_iterator_assign(lhs, rhs)
		class(set_object_iterator), intent(out) :: lhs
		type(set_object_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_object_iterator_finalize(this)
		type(set_object_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_object_finalize(this)
		type(set_object), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_object_release(this, i)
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

module collections_set_any
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object, fnv1a, to_bytes
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: set_any_item
		class(*), allocatable :: key
		integer(i8) :: hash = 0_i8
		integer :: next = 0
		logical :: occupied = .false.
	end type

	type, extends(iterator), public :: set_any_iterator
	private
		class(set_any), pointer :: set => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => set_any_iterator_move_next
		procedure, pass(this), public :: reset => set_any_iterator_reset
		procedure, pass(lhs), private :: assign => set_any_iterator_assign
		generic :: assignment(=) => assign
		final :: set_any_iterator_finalize
	end type

	type, extends(iterable), public :: set_any
	private
		type(set_any_item), allocatable :: items(:)
		integer, allocatable :: buckets(:)
		integer :: used = 0
		integer :: capacity_ = 0
		integer :: bucket_count = 0
	contains
		procedure, pass(this), public :: add => set_any_add
		procedure, pass(this), public :: remove => set_any_remove
		procedure, pass(this), public :: contains => set_any_contains
		procedure, pass(this), public :: clear => set_any_clear
		procedure, pass(this), public :: size => set_any_size
		procedure, pass(this), public :: is_empty => set_any_is_empty
		procedure, pass(this), public :: capacity => set_any_capacity
		procedure, pass(this), public :: get_iterator => set_any_get_iterator
		final :: set_any_finalize
	end type

	interface add
		module procedure :: set_any_add
	end interface

	interface remove
		module procedure :: set_any_remove
	end interface

	interface contains
		module procedure :: set_any_contains
	end interface

	interface clear
		module procedure :: set_any_clear
	end interface

	interface size
		module procedure :: set_any_size
	end interface

	interface is_empty
		module procedure :: set_any_is_empty
	end interface

	interface capacity
		module procedure :: set_any_capacity
	end interface

	interface get_iterator
		module procedure :: set_any_get_iterator
	end interface

	interface set_any
		module procedure :: set_any_from_array
		module procedure :: set_any_from_iterable
	end interface

contains

	function set_any_from_array(values) result(this)

		class(*), intent(in) :: values(:)

		type(set_any) :: this
		integer :: i

		do i = 1, size(values)
			call this%add(values(i))
		end do
	end function

	function set_any_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(set_any) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			call this%add(it%current)

		end do
	end function

	function set_any_hash(key) result(hash)
		class(*), intent(in) :: key
!private
		integer(i8) :: hash

		integer(i1), allocatable :: bytes(:)

		call to_bytes(key, bytes)
		hash = fnv1a(bytes)

	end function

	logical function set_any_key_equal(lhs, rhs) result(equal)
		class(*), intent(in) :: lhs
		class(*), intent(in) :: rhs

		equal = lhs .equals. rhs

	end function

	pure integer function set_any_bucket(this, hash) result(bucket)
		class(set_any), intent(in) :: this
		integer(i8), intent(in) :: hash
!private
		integer(i8) :: value

		value = iand(hash, int(z'7FFFFFFFFFFFFFFF', i8))
		bucket = int(mod(value, int(this%bucket_count, i8))) + 1
	end function

	integer function set_any_find_slot(this, key, hash) result(slot)
		class(set_any), intent(in) :: this
		class(*), intent(in) :: key
		integer(i8), intent(in) :: hash
!private
		integer :: bucket, index

		slot = 0
		if (this%bucket_count == 0) return
		if (.not. allocated(this%items)) return
		bucket = set_any_bucket(this, hash)

		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_any_key_equal( &
						this%items(index)%key, key)) then
						slot = index
						return
					end if
				end if
			end if
			index = this%items(index)%next
		end do
	end function

	logical function set_any_contains(this, key)
		class(set_any), intent(in) :: this
		class(*), intent(in) :: key
!private
		integer(i8) :: hash

		hash = set_any_hash(key)

		set_any_contains = set_any_find_slot(this, key, hash) /= 0
	end function

	subroutine set_any_add(this, key)
		class(set_any), intent(inout) :: this
		class(*), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, slot

		hash = set_any_hash(key)

		slot = set_any_find_slot(this, key, hash)
		if (slot /= 0) return

		if (.not. allocated(this%items)) then
			call set_any_allocate(this, 8)
		else if (this%used == size(this%items)) then
			call set_any_grow(this)
		end if

		slot = set_any_free_slot(this)
		this%used = this%used + 1
		this%items(slot)%occupied = .true.
		this%items(slot)%hash = hash

		allocate(this%items(slot)%key, source=key)

		bucket = set_any_bucket(this, hash)
		this%items(slot)%next = this%buckets(bucket)
		this%buckets(bucket) = slot
	end subroutine

	integer function set_any_free_slot(this) result(slot)
		class(set_any), intent(inout) :: this
!private
		integer :: i

		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		call set_any_grow(this)
		do i = 1, size(this%items)
			if (.not. this%items(i)%occupied) then
				slot = i
				return
			end if
		end do
		error stop "set: no free slot"
	end function

	subroutine set_any_remove(this, key)
		class(set_any), intent(inout) :: this
		class(*), intent(in) :: key
!private
		integer(i8) :: hash
		integer :: bucket, index, previous, slot

		hash = set_any_hash(key)
		if (this%bucket_count == 0) return
		bucket = set_any_bucket(this, hash)
		previous = 0
		index = this%buckets(bucket)
		do while (index /= 0)
			if (this%items(index)%occupied) then
				if (this%items(index)%hash == hash) then
					if (set_any_key_equal(this%items(index)%key, key)) then
						slot = index
						if (previous == 0) then
							this%buckets(bucket) = this%items(index)%next
						else
							this%items(previous)%next = this%items(index)%next
						end if
						call set_any_release(this, slot)
						this%used = this%used - 1
						return
					end if
				end if
			end if
			previous = index
			index = this%items(index)%next
		end do
	end subroutine

	subroutine set_any_release(this, slot)
		class(set_any), intent(inout) :: this
		integer, intent(in) :: slot

		if (allocated(this%items(slot)%key)) then
			deallocate(this%items(slot)%key)
		end if

		this%items(slot)%hash = 0_i8
		this%items(slot)%next = 0
		this%items(slot)%occupied = .false.
	end subroutine

	subroutine set_any_clear(this)
		class(set_any), intent(inout) :: this
!private
		integer :: i

		if (.not. allocated(this%items)) then
			this%used = 0
			return
		end if

		do i = 1, size(this%items)
			if (this%items(i)%occupied) then
				call set_any_release(this, i)
			end if
		end do

		if (allocated(this%buckets)) then
			this%buckets = 0
		end if
		this%used = 0
	end subroutine

	pure integer function set_any_size(this)
		class(set_any), intent(in) :: this

		set_any_size = this%used
	end function

	pure logical function set_any_is_empty(this)
		class(set_any), intent(in) :: this

		set_any_is_empty = this%used == 0
	end function

	pure integer function set_any_capacity(this)
		class(set_any), intent(in) :: this

		if (allocated(this%items)) then
			set_any_capacity = size(this%items)
		else
			set_any_capacity = 0
		end if
	end function

	subroutine set_any_allocate(this, capacity)
		class(set_any), intent(inout) :: this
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

	subroutine set_any_grow(this)
		class(set_any), intent(inout) :: this
!private
		type(set_any_item), allocatable :: old(:)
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

			call move_alloc(old(i)%key, this%items(i)%key)

			bucket = set_any_bucket(this, this%items(i)%hash)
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

	function set_any_get_iterator(this) result(it)
		class(set_any), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(set_any_iterator :: it)
		select type(it)
		type is (set_any_iterator)
			it%set => this
			it%index = 1
			nullify(it%current)
		end select
	end function

	logical function set_any_iterator_move_next(this)
		class(set_any_iterator), target, intent(inout) :: this
!private
		set_any_iterator_move_next = .false.

		nullify(this%current)
		if (.not. associated(this%set)) return
		do while (this%index <= size(this%set%items))
			if (this%set%items(this%index)%occupied) then
				this%current => this%set%items(this%index)%key
				this%index = this%index + 1
				set_any_iterator_move_next = .true.
				return
			end if
			this%index = this%index + 1
		end do
	end function

	subroutine set_any_iterator_reset(this)
		class(set_any_iterator), intent(inout) :: this

		this%index = 1
		nullify(this%current)
	end subroutine

	subroutine set_any_iterator_assign(lhs, rhs)
		class(set_any_iterator), intent(out) :: lhs
		type(set_any_iterator), intent(in) :: rhs

		lhs%set => rhs%set
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine set_any_iterator_finalize(this)
		type(set_any_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%set)
	end subroutine

	subroutine set_any_finalize(this)
		type(set_any), intent(inout) :: this
!private
		integer :: i

		if (allocated(this%items)) then
			do i = 1, size(this%items)
				if (this%items(i)%occupied) then
					call set_any_release(this, i)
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

module collections_set
    use collections_set_int8
    use collections_set_int16
    use collections_set_int32
    use collections_set_int64
    use collections_set_real32
    use collections_set_real64
#ifdef _R16
    use collections_set_real128
#endif
    use collections_set_complex32
    use collections_set_complex64
#ifdef _R16
    use collections_set_complex128
#endif
    use collections_set_logical
    use collections_set_string
    use collections_set_object
    use collections_set_equatable
    use collections_set_any
end module

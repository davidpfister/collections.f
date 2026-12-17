! Generated from include/List.t90 by tools/Update-Collections.ps1.
! Do not edit: change the template and regenerate.

module collections_list_int8
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: list_int8_iterator
	private
		class(list_int8), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_int8_iterator_move_next
		procedure, pass(this), public :: reset     => list_int8_iterator_reset
		procedure, pass(lhs), private :: assign => list_int8_iterator_assign
		generic :: assignment(=) => assign
		final :: list_int8_iterator_finalize
	end type

	type, extends(iterable), public :: list_int8
	private

		integer(i1), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_int8_add
		procedure, pass(this), public :: insert       => list_int8_insert
		procedure, pass(this), public :: remove       => list_int8_remove
		procedure, pass(this), public :: remove_at    => list_int8_remove_at
		procedure, pass(this), public :: contains     => list_int8_contains
		procedure, pass(this), public :: at           => list_int8_at
		procedure, pass(this), public :: get          => list_int8_get
		procedure, pass(this), public :: set          => list_int8_set
		procedure, pass(this), public :: clear        => list_int8_clear
		procedure, pass(this), public :: size         => list_int8_size
		procedure, pass(this), public :: is_empty     => list_int8_is_empty
		procedure, pass(this), public :: capacity     => list_int8_capacity
		procedure, pass(this), public :: get_iterator => list_int8_get_iterator
		final :: list_int8_finalize
	end type

	interface add
		module procedure :: list_int8_add
	end interface

	interface insert
		module procedure :: list_int8_insert
	end interface

	interface remove
		module procedure :: list_int8_remove
	end interface

	interface remove_at
		module procedure :: list_int8_remove_at
	end interface

	interface contains
		module procedure :: list_int8_contains
	end interface

	interface at
		module procedure :: list_int8_at
	end interface

	interface get
		module procedure :: list_int8_get
	end interface

	interface set
		module procedure :: list_int8_set
	end interface

	interface clear
		module procedure :: list_int8_clear
	end interface

	interface size
		module procedure :: list_int8_size
	end interface

	interface is_empty
		module procedure :: list_int8_is_empty
	end interface

	interface capacity
		module procedure :: list_int8_capacity
	end interface

	interface get_iterator
		module procedure :: list_int8_get_iterator
	end interface

	interface list_int8
		module procedure :: list_int8_from_array
		module procedure :: list_int8_from_iterable
	end interface

contains

	function list_int8_from_array(values) result(this)

		integer(i1), intent(in) :: values(:)

		type(list_int8) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_int8_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_int8) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i1))
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_int8_add(this,value)
		class(list_int8), intent(inout) :: this

		integer(i1), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_int8_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_int8_insert(this,index,value)
		class(list_int8), intent(inout) :: this
		integer, intent(in) :: index

		integer(i1), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_int8_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_int8_remove(this,value)
		class(list_int8), intent(inout) :: this

		integer(i1), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_int8_remove_at(this,index)
		class(list_int8), intent(inout) :: this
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

	logical function list_int8_contains(this,value)
		class(list_int8), intent(in) :: this

		integer(i1), intent(in) :: value

!private
		integer :: i

		list_int8_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				list_int8_contains = .true.
				return
			end if
		end do
	end function

	function list_int8_at(this,index) result(value)
		class(list_int8), target, intent(in) :: this
		integer, intent(in) :: index
		integer(i1), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_int8_get(this,index) result(value)
		class(list_int8), intent(in) :: this
		integer, intent(in) :: index

		integer(i1) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_int8_set(this,index,value)
		class(list_int8), intent(inout) :: this
		integer, intent(in) :: index

		integer(i1), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_int8_clear(this)
		class(list_int8), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_int8_size(this)
		class(list_int8), intent(in) :: this

		list_int8_size = this%used
	end function

	pure logical function list_int8_is_empty(this)
		class(list_int8), intent(in) :: this

		list_int8_is_empty = this%used == 0
	end function

	pure integer function list_int8_capacity(this)
		class(list_int8), intent(in) :: this

		if (allocated(this%items)) then
			list_int8_capacity = size(this%items)
		else
			list_int8_capacity = 0
		end if
	end function

	subroutine list_int8_grow(this)
		class(list_int8), intent(inout) :: this
!private

		integer(i1), allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_int8_get_iterator(this) result(it)
		class(list_int8), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_int8_iterator :: it)
		select type (it)
		type is (list_int8_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_int8_iterator_move_next(this)
		class(list_int8_iterator), target, intent(inout) :: this

		list_int8_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_int8_iterator_move_next = .true.
	end function

	subroutine list_int8_iterator_reset(this)
		class(list_int8_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_int8_iterator_assign(lhs,rhs)
		class(list_int8_iterator), intent(out) :: lhs
		type(list_int8_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_int8_iterator_finalize(this)
		type(list_int8_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_int8_finalize(this)
		type(list_int8), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_list_int16
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: list_int16_iterator
	private
		class(list_int16), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_int16_iterator_move_next
		procedure, pass(this), public :: reset     => list_int16_iterator_reset
		procedure, pass(lhs), private :: assign => list_int16_iterator_assign
		generic :: assignment(=) => assign
		final :: list_int16_iterator_finalize
	end type

	type, extends(iterable), public :: list_int16
	private

		integer(i2), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_int16_add
		procedure, pass(this), public :: insert       => list_int16_insert
		procedure, pass(this), public :: remove       => list_int16_remove
		procedure, pass(this), public :: remove_at    => list_int16_remove_at
		procedure, pass(this), public :: contains     => list_int16_contains
		procedure, pass(this), public :: at           => list_int16_at
		procedure, pass(this), public :: get          => list_int16_get
		procedure, pass(this), public :: set          => list_int16_set
		procedure, pass(this), public :: clear        => list_int16_clear
		procedure, pass(this), public :: size         => list_int16_size
		procedure, pass(this), public :: is_empty     => list_int16_is_empty
		procedure, pass(this), public :: capacity     => list_int16_capacity
		procedure, pass(this), public :: get_iterator => list_int16_get_iterator
		final :: list_int16_finalize
	end type

	interface add
		module procedure :: list_int16_add
	end interface

	interface insert
		module procedure :: list_int16_insert
	end interface

	interface remove
		module procedure :: list_int16_remove
	end interface

	interface remove_at
		module procedure :: list_int16_remove_at
	end interface

	interface contains
		module procedure :: list_int16_contains
	end interface

	interface at
		module procedure :: list_int16_at
	end interface

	interface get
		module procedure :: list_int16_get
	end interface

	interface set
		module procedure :: list_int16_set
	end interface

	interface clear
		module procedure :: list_int16_clear
	end interface

	interface size
		module procedure :: list_int16_size
	end interface

	interface is_empty
		module procedure :: list_int16_is_empty
	end interface

	interface capacity
		module procedure :: list_int16_capacity
	end interface

	interface get_iterator
		module procedure :: list_int16_get_iterator
	end interface

	interface list_int16
		module procedure :: list_int16_from_array
		module procedure :: list_int16_from_iterable
	end interface

contains

	function list_int16_from_array(values) result(this)

		integer(i2), intent(in) :: values(:)

		type(list_int16) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_int16_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_int16) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i2))
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_int16_add(this,value)
		class(list_int16), intent(inout) :: this

		integer(i2), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_int16_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_int16_insert(this,index,value)
		class(list_int16), intent(inout) :: this
		integer, intent(in) :: index

		integer(i2), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_int16_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_int16_remove(this,value)
		class(list_int16), intent(inout) :: this

		integer(i2), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_int16_remove_at(this,index)
		class(list_int16), intent(inout) :: this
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

	logical function list_int16_contains(this,value)
		class(list_int16), intent(in) :: this

		integer(i2), intent(in) :: value

!private
		integer :: i

		list_int16_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				list_int16_contains = .true.
				return
			end if
		end do
	end function

	function list_int16_at(this,index) result(value)
		class(list_int16), target, intent(in) :: this
		integer, intent(in) :: index
		integer(i2), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_int16_get(this,index) result(value)
		class(list_int16), intent(in) :: this
		integer, intent(in) :: index

		integer(i2) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_int16_set(this,index,value)
		class(list_int16), intent(inout) :: this
		integer, intent(in) :: index

		integer(i2), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_int16_clear(this)
		class(list_int16), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_int16_size(this)
		class(list_int16), intent(in) :: this

		list_int16_size = this%used
	end function

	pure logical function list_int16_is_empty(this)
		class(list_int16), intent(in) :: this

		list_int16_is_empty = this%used == 0
	end function

	pure integer function list_int16_capacity(this)
		class(list_int16), intent(in) :: this

		if (allocated(this%items)) then
			list_int16_capacity = size(this%items)
		else
			list_int16_capacity = 0
		end if
	end function

	subroutine list_int16_grow(this)
		class(list_int16), intent(inout) :: this
!private

		integer(i2), allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_int16_get_iterator(this) result(it)
		class(list_int16), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_int16_iterator :: it)
		select type (it)
		type is (list_int16_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_int16_iterator_move_next(this)
		class(list_int16_iterator), target, intent(inout) :: this

		list_int16_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_int16_iterator_move_next = .true.
	end function

	subroutine list_int16_iterator_reset(this)
		class(list_int16_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_int16_iterator_assign(lhs,rhs)
		class(list_int16_iterator), intent(out) :: lhs
		type(list_int16_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_int16_iterator_finalize(this)
		type(list_int16_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_int16_finalize(this)
		type(list_int16), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_list_int32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: list_int32_iterator
	private
		class(list_int32), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_int32_iterator_move_next
		procedure, pass(this), public :: reset     => list_int32_iterator_reset
		procedure, pass(lhs), private :: assign => list_int32_iterator_assign
		generic :: assignment(=) => assign
		final :: list_int32_iterator_finalize
	end type

	type, extends(iterable), public :: list_int32
	private

		integer(i4), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_int32_add
		procedure, pass(this), public :: insert       => list_int32_insert
		procedure, pass(this), public :: remove       => list_int32_remove
		procedure, pass(this), public :: remove_at    => list_int32_remove_at
		procedure, pass(this), public :: contains     => list_int32_contains
		procedure, pass(this), public :: at           => list_int32_at
		procedure, pass(this), public :: get          => list_int32_get
		procedure, pass(this), public :: set          => list_int32_set
		procedure, pass(this), public :: clear        => list_int32_clear
		procedure, pass(this), public :: size         => list_int32_size
		procedure, pass(this), public :: is_empty     => list_int32_is_empty
		procedure, pass(this), public :: capacity     => list_int32_capacity
		procedure, pass(this), public :: get_iterator => list_int32_get_iterator
		final :: list_int32_finalize
	end type

	interface add
		module procedure :: list_int32_add
	end interface

	interface insert
		module procedure :: list_int32_insert
	end interface

	interface remove
		module procedure :: list_int32_remove
	end interface

	interface remove_at
		module procedure :: list_int32_remove_at
	end interface

	interface contains
		module procedure :: list_int32_contains
	end interface

	interface at
		module procedure :: list_int32_at
	end interface

	interface get
		module procedure :: list_int32_get
	end interface

	interface set
		module procedure :: list_int32_set
	end interface

	interface clear
		module procedure :: list_int32_clear
	end interface

	interface size
		module procedure :: list_int32_size
	end interface

	interface is_empty
		module procedure :: list_int32_is_empty
	end interface

	interface capacity
		module procedure :: list_int32_capacity
	end interface

	interface get_iterator
		module procedure :: list_int32_get_iterator
	end interface

	interface list_int32
		module procedure :: list_int32_from_array
		module procedure :: list_int32_from_iterable
	end interface

contains

	function list_int32_from_array(values) result(this)

		integer(i4), intent(in) :: values(:)

		type(list_int32) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_int32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_int32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i4))
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_int32_add(this,value)
		class(list_int32), intent(inout) :: this

		integer(i4), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_int32_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_int32_insert(this,index,value)
		class(list_int32), intent(inout) :: this
		integer, intent(in) :: index

		integer(i4), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_int32_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_int32_remove(this,value)
		class(list_int32), intent(inout) :: this

		integer(i4), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_int32_remove_at(this,index)
		class(list_int32), intent(inout) :: this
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

	logical function list_int32_contains(this,value)
		class(list_int32), intent(in) :: this

		integer(i4), intent(in) :: value

!private
		integer :: i

		list_int32_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				list_int32_contains = .true.
				return
			end if
		end do
	end function

	function list_int32_at(this,index) result(value)
		class(list_int32), target, intent(in) :: this
		integer, intent(in) :: index
		integer(i4), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_int32_get(this,index) result(value)
		class(list_int32), intent(in) :: this
		integer, intent(in) :: index

		integer(i4) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_int32_set(this,index,value)
		class(list_int32), intent(inout) :: this
		integer, intent(in) :: index

		integer(i4), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_int32_clear(this)
		class(list_int32), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_int32_size(this)
		class(list_int32), intent(in) :: this

		list_int32_size = this%used
	end function

	pure logical function list_int32_is_empty(this)
		class(list_int32), intent(in) :: this

		list_int32_is_empty = this%used == 0
	end function

	pure integer function list_int32_capacity(this)
		class(list_int32), intent(in) :: this

		if (allocated(this%items)) then
			list_int32_capacity = size(this%items)
		else
			list_int32_capacity = 0
		end if
	end function

	subroutine list_int32_grow(this)
		class(list_int32), intent(inout) :: this
!private

		integer(i4), allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_int32_get_iterator(this) result(it)
		class(list_int32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_int32_iterator :: it)
		select type (it)
		type is (list_int32_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_int32_iterator_move_next(this)
		class(list_int32_iterator), target, intent(inout) :: this

		list_int32_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_int32_iterator_move_next = .true.
	end function

	subroutine list_int32_iterator_reset(this)
		class(list_int32_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_int32_iterator_assign(lhs,rhs)
		class(list_int32_iterator), intent(out) :: lhs
		type(list_int32_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_int32_iterator_finalize(this)
		type(list_int32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_int32_finalize(this)
		type(list_int32), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_list_int64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: list_int64_iterator
	private
		class(list_int64), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_int64_iterator_move_next
		procedure, pass(this), public :: reset     => list_int64_iterator_reset
		procedure, pass(lhs), private :: assign => list_int64_iterator_assign
		generic :: assignment(=) => assign
		final :: list_int64_iterator_finalize
	end type

	type, extends(iterable), public :: list_int64
	private

		integer(i8), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_int64_add
		procedure, pass(this), public :: insert       => list_int64_insert
		procedure, pass(this), public :: remove       => list_int64_remove
		procedure, pass(this), public :: remove_at    => list_int64_remove_at
		procedure, pass(this), public :: contains     => list_int64_contains
		procedure, pass(this), public :: at           => list_int64_at
		procedure, pass(this), public :: get          => list_int64_get
		procedure, pass(this), public :: set          => list_int64_set
		procedure, pass(this), public :: clear        => list_int64_clear
		procedure, pass(this), public :: size         => list_int64_size
		procedure, pass(this), public :: is_empty     => list_int64_is_empty
		procedure, pass(this), public :: capacity     => list_int64_capacity
		procedure, pass(this), public :: get_iterator => list_int64_get_iterator
		final :: list_int64_finalize
	end type

	interface add
		module procedure :: list_int64_add
	end interface

	interface insert
		module procedure :: list_int64_insert
	end interface

	interface remove
		module procedure :: list_int64_remove
	end interface

	interface remove_at
		module procedure :: list_int64_remove_at
	end interface

	interface contains
		module procedure :: list_int64_contains
	end interface

	interface at
		module procedure :: list_int64_at
	end interface

	interface get
		module procedure :: list_int64_get
	end interface

	interface set
		module procedure :: list_int64_set
	end interface

	interface clear
		module procedure :: list_int64_clear
	end interface

	interface size
		module procedure :: list_int64_size
	end interface

	interface is_empty
		module procedure :: list_int64_is_empty
	end interface

	interface capacity
		module procedure :: list_int64_capacity
	end interface

	interface get_iterator
		module procedure :: list_int64_get_iterator
	end interface

	interface list_int64
		module procedure :: list_int64_from_array
		module procedure :: list_int64_from_iterable
	end interface

contains

	function list_int64_from_array(values) result(this)

		integer(i8), intent(in) :: values(:)

		type(list_int64) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_int64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_int64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (integer(i8))
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_int64_add(this,value)
		class(list_int64), intent(inout) :: this

		integer(i8), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_int64_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_int64_insert(this,index,value)
		class(list_int64), intent(inout) :: this
		integer, intent(in) :: index

		integer(i8), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_int64_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_int64_remove(this,value)
		class(list_int64), intent(inout) :: this

		integer(i8), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_int64_remove_at(this,index)
		class(list_int64), intent(inout) :: this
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

	logical function list_int64_contains(this,value)
		class(list_int64), intent(in) :: this

		integer(i8), intent(in) :: value

!private
		integer :: i

		list_int64_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				list_int64_contains = .true.
				return
			end if
		end do
	end function

	function list_int64_at(this,index) result(value)
		class(list_int64), target, intent(in) :: this
		integer, intent(in) :: index
		integer(i8), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_int64_get(this,index) result(value)
		class(list_int64), intent(in) :: this
		integer, intent(in) :: index

		integer(i8) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_int64_set(this,index,value)
		class(list_int64), intent(inout) :: this
		integer, intent(in) :: index

		integer(i8), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_int64_clear(this)
		class(list_int64), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_int64_size(this)
		class(list_int64), intent(in) :: this

		list_int64_size = this%used
	end function

	pure logical function list_int64_is_empty(this)
		class(list_int64), intent(in) :: this

		list_int64_is_empty = this%used == 0
	end function

	pure integer function list_int64_capacity(this)
		class(list_int64), intent(in) :: this

		if (allocated(this%items)) then
			list_int64_capacity = size(this%items)
		else
			list_int64_capacity = 0
		end if
	end function

	subroutine list_int64_grow(this)
		class(list_int64), intent(inout) :: this
!private

		integer(i8), allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_int64_get_iterator(this) result(it)
		class(list_int64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_int64_iterator :: it)
		select type (it)
		type is (list_int64_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_int64_iterator_move_next(this)
		class(list_int64_iterator), target, intent(inout) :: this

		list_int64_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_int64_iterator_move_next = .true.
	end function

	subroutine list_int64_iterator_reset(this)
		class(list_int64_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_int64_iterator_assign(lhs,rhs)
		class(list_int64_iterator), intent(out) :: lhs
		type(list_int64_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_int64_iterator_finalize(this)
		type(list_int64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_int64_finalize(this)
		type(list_int64), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_list_real32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: list_real32_iterator
	private
		class(list_real32), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_real32_iterator_move_next
		procedure, pass(this), public :: reset     => list_real32_iterator_reset
		procedure, pass(lhs), private :: assign => list_real32_iterator_assign
		generic :: assignment(=) => assign
		final :: list_real32_iterator_finalize
	end type

	type, extends(iterable), public :: list_real32
	private

		real(r4), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_real32_add
		procedure, pass(this), public :: insert       => list_real32_insert
		procedure, pass(this), public :: remove       => list_real32_remove
		procedure, pass(this), public :: remove_at    => list_real32_remove_at
		procedure, pass(this), public :: contains     => list_real32_contains
		procedure, pass(this), public :: at           => list_real32_at
		procedure, pass(this), public :: get          => list_real32_get
		procedure, pass(this), public :: set          => list_real32_set
		procedure, pass(this), public :: clear        => list_real32_clear
		procedure, pass(this), public :: size         => list_real32_size
		procedure, pass(this), public :: is_empty     => list_real32_is_empty
		procedure, pass(this), public :: capacity     => list_real32_capacity
		procedure, pass(this), public :: get_iterator => list_real32_get_iterator
		final :: list_real32_finalize
	end type

	interface add
		module procedure :: list_real32_add
	end interface

	interface insert
		module procedure :: list_real32_insert
	end interface

	interface remove
		module procedure :: list_real32_remove
	end interface

	interface remove_at
		module procedure :: list_real32_remove_at
	end interface

	interface contains
		module procedure :: list_real32_contains
	end interface

	interface at
		module procedure :: list_real32_at
	end interface

	interface get
		module procedure :: list_real32_get
	end interface

	interface set
		module procedure :: list_real32_set
	end interface

	interface clear
		module procedure :: list_real32_clear
	end interface

	interface size
		module procedure :: list_real32_size
	end interface

	interface is_empty
		module procedure :: list_real32_is_empty
	end interface

	interface capacity
		module procedure :: list_real32_capacity
	end interface

	interface get_iterator
		module procedure :: list_real32_get_iterator
	end interface

	interface list_real32
		module procedure :: list_real32_from_array
		module procedure :: list_real32_from_iterable
	end interface

contains

	function list_real32_from_array(values) result(this)

		real(r4), intent(in) :: values(:)

		type(list_real32) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_real32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_real32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r4))
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_real32_add(this,value)
		class(list_real32), intent(inout) :: this

		real(r4), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_real32_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_real32_insert(this,index,value)
		class(list_real32), intent(inout) :: this
		integer, intent(in) :: index

		real(r4), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_real32_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_real32_remove(this,value)
		class(list_real32), intent(inout) :: this

		real(r4), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_real32_remove_at(this,index)
		class(list_real32), intent(inout) :: this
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

	logical function list_real32_contains(this,value)
		class(list_real32), intent(in) :: this

		real(r4), intent(in) :: value

!private
		integer :: i

		list_real32_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				list_real32_contains = .true.
				return
			end if
		end do
	end function

	function list_real32_at(this,index) result(value)
		class(list_real32), target, intent(in) :: this
		integer, intent(in) :: index
		real(r4), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_real32_get(this,index) result(value)
		class(list_real32), intent(in) :: this
		integer, intent(in) :: index

		real(r4) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_real32_set(this,index,value)
		class(list_real32), intent(inout) :: this
		integer, intent(in) :: index

		real(r4), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_real32_clear(this)
		class(list_real32), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_real32_size(this)
		class(list_real32), intent(in) :: this

		list_real32_size = this%used
	end function

	pure logical function list_real32_is_empty(this)
		class(list_real32), intent(in) :: this

		list_real32_is_empty = this%used == 0
	end function

	pure integer function list_real32_capacity(this)
		class(list_real32), intent(in) :: this

		if (allocated(this%items)) then
			list_real32_capacity = size(this%items)
		else
			list_real32_capacity = 0
		end if
	end function

	subroutine list_real32_grow(this)
		class(list_real32), intent(inout) :: this
!private

		real(r4), allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_real32_get_iterator(this) result(it)
		class(list_real32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_real32_iterator :: it)
		select type (it)
		type is (list_real32_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_real32_iterator_move_next(this)
		class(list_real32_iterator), target, intent(inout) :: this

		list_real32_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_real32_iterator_move_next = .true.
	end function

	subroutine list_real32_iterator_reset(this)
		class(list_real32_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_real32_iterator_assign(lhs,rhs)
		class(list_real32_iterator), intent(out) :: lhs
		type(list_real32_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_real32_iterator_finalize(this)
		type(list_real32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_real32_finalize(this)
		type(list_real32), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_list_real64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: list_real64_iterator
	private
		class(list_real64), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_real64_iterator_move_next
		procedure, pass(this), public :: reset     => list_real64_iterator_reset
		procedure, pass(lhs), private :: assign => list_real64_iterator_assign
		generic :: assignment(=) => assign
		final :: list_real64_iterator_finalize
	end type

	type, extends(iterable), public :: list_real64
	private

		real(r8), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_real64_add
		procedure, pass(this), public :: insert       => list_real64_insert
		procedure, pass(this), public :: remove       => list_real64_remove
		procedure, pass(this), public :: remove_at    => list_real64_remove_at
		procedure, pass(this), public :: contains     => list_real64_contains
		procedure, pass(this), public :: at           => list_real64_at
		procedure, pass(this), public :: get          => list_real64_get
		procedure, pass(this), public :: set          => list_real64_set
		procedure, pass(this), public :: clear        => list_real64_clear
		procedure, pass(this), public :: size         => list_real64_size
		procedure, pass(this), public :: is_empty     => list_real64_is_empty
		procedure, pass(this), public :: capacity     => list_real64_capacity
		procedure, pass(this), public :: get_iterator => list_real64_get_iterator
		final :: list_real64_finalize
	end type

	interface add
		module procedure :: list_real64_add
	end interface

	interface insert
		module procedure :: list_real64_insert
	end interface

	interface remove
		module procedure :: list_real64_remove
	end interface

	interface remove_at
		module procedure :: list_real64_remove_at
	end interface

	interface contains
		module procedure :: list_real64_contains
	end interface

	interface at
		module procedure :: list_real64_at
	end interface

	interface get
		module procedure :: list_real64_get
	end interface

	interface set
		module procedure :: list_real64_set
	end interface

	interface clear
		module procedure :: list_real64_clear
	end interface

	interface size
		module procedure :: list_real64_size
	end interface

	interface is_empty
		module procedure :: list_real64_is_empty
	end interface

	interface capacity
		module procedure :: list_real64_capacity
	end interface

	interface get_iterator
		module procedure :: list_real64_get_iterator
	end interface

	interface list_real64
		module procedure :: list_real64_from_array
		module procedure :: list_real64_from_iterable
	end interface

contains

	function list_real64_from_array(values) result(this)

		real(r8), intent(in) :: values(:)

		type(list_real64) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_real64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_real64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r8))
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_real64_add(this,value)
		class(list_real64), intent(inout) :: this

		real(r8), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_real64_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_real64_insert(this,index,value)
		class(list_real64), intent(inout) :: this
		integer, intent(in) :: index

		real(r8), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_real64_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_real64_remove(this,value)
		class(list_real64), intent(inout) :: this

		real(r8), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_real64_remove_at(this,index)
		class(list_real64), intent(inout) :: this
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

	logical function list_real64_contains(this,value)
		class(list_real64), intent(in) :: this

		real(r8), intent(in) :: value

!private
		integer :: i

		list_real64_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				list_real64_contains = .true.
				return
			end if
		end do
	end function

	function list_real64_at(this,index) result(value)
		class(list_real64), target, intent(in) :: this
		integer, intent(in) :: index
		real(r8), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_real64_get(this,index) result(value)
		class(list_real64), intent(in) :: this
		integer, intent(in) :: index

		real(r8) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_real64_set(this,index,value)
		class(list_real64), intent(inout) :: this
		integer, intent(in) :: index

		real(r8), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_real64_clear(this)
		class(list_real64), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_real64_size(this)
		class(list_real64), intent(in) :: this

		list_real64_size = this%used
	end function

	pure logical function list_real64_is_empty(this)
		class(list_real64), intent(in) :: this

		list_real64_is_empty = this%used == 0
	end function

	pure integer function list_real64_capacity(this)
		class(list_real64), intent(in) :: this

		if (allocated(this%items)) then
			list_real64_capacity = size(this%items)
		else
			list_real64_capacity = 0
		end if
	end function

	subroutine list_real64_grow(this)
		class(list_real64), intent(inout) :: this
!private

		real(r8), allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_real64_get_iterator(this) result(it)
		class(list_real64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_real64_iterator :: it)
		select type (it)
		type is (list_real64_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_real64_iterator_move_next(this)
		class(list_real64_iterator), target, intent(inout) :: this

		list_real64_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_real64_iterator_move_next = .true.
	end function

	subroutine list_real64_iterator_reset(this)
		class(list_real64_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_real64_iterator_assign(lhs,rhs)
		class(list_real64_iterator), intent(out) :: lhs
		type(list_real64_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_real64_iterator_finalize(this)
		type(list_real64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_real64_finalize(this)
		type(list_real64), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

#ifdef _R16

module collections_list_real128
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: list_real128_iterator
	private
		class(list_real128), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_real128_iterator_move_next
		procedure, pass(this), public :: reset     => list_real128_iterator_reset
		procedure, pass(lhs), private :: assign => list_real128_iterator_assign
		generic :: assignment(=) => assign
		final :: list_real128_iterator_finalize
	end type

	type, extends(iterable), public :: list_real128
	private

		real(r16), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_real128_add
		procedure, pass(this), public :: insert       => list_real128_insert
		procedure, pass(this), public :: remove       => list_real128_remove
		procedure, pass(this), public :: remove_at    => list_real128_remove_at
		procedure, pass(this), public :: contains     => list_real128_contains
		procedure, pass(this), public :: at           => list_real128_at
		procedure, pass(this), public :: get          => list_real128_get
		procedure, pass(this), public :: set          => list_real128_set
		procedure, pass(this), public :: clear        => list_real128_clear
		procedure, pass(this), public :: size         => list_real128_size
		procedure, pass(this), public :: is_empty     => list_real128_is_empty
		procedure, pass(this), public :: capacity     => list_real128_capacity
		procedure, pass(this), public :: get_iterator => list_real128_get_iterator
		final :: list_real128_finalize
	end type

	interface add
		module procedure :: list_real128_add
	end interface

	interface insert
		module procedure :: list_real128_insert
	end interface

	interface remove
		module procedure :: list_real128_remove
	end interface

	interface remove_at
		module procedure :: list_real128_remove_at
	end interface

	interface contains
		module procedure :: list_real128_contains
	end interface

	interface at
		module procedure :: list_real128_at
	end interface

	interface get
		module procedure :: list_real128_get
	end interface

	interface set
		module procedure :: list_real128_set
	end interface

	interface clear
		module procedure :: list_real128_clear
	end interface

	interface size
		module procedure :: list_real128_size
	end interface

	interface is_empty
		module procedure :: list_real128_is_empty
	end interface

	interface capacity
		module procedure :: list_real128_capacity
	end interface

	interface get_iterator
		module procedure :: list_real128_get_iterator
	end interface

	interface list_real128
		module procedure :: list_real128_from_array
		module procedure :: list_real128_from_iterable
	end interface

contains

	function list_real128_from_array(values) result(this)

		real(r16), intent(in) :: values(:)

		type(list_real128) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_real128_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_real128) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (real(r16))
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_real128_add(this,value)
		class(list_real128), intent(inout) :: this

		real(r16), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_real128_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_real128_insert(this,index,value)
		class(list_real128), intent(inout) :: this
		integer, intent(in) :: index

		real(r16), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_real128_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_real128_remove(this,value)
		class(list_real128), intent(inout) :: this

		real(r16), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_real128_remove_at(this,index)
		class(list_real128), intent(inout) :: this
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

	logical function list_real128_contains(this,value)
		class(list_real128), intent(in) :: this

		real(r16), intent(in) :: value

!private
		integer :: i

		list_real128_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				list_real128_contains = .true.
				return
			end if
		end do
	end function

	function list_real128_at(this,index) result(value)
		class(list_real128), target, intent(in) :: this
		integer, intent(in) :: index
		real(r16), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_real128_get(this,index) result(value)
		class(list_real128), intent(in) :: this
		integer, intent(in) :: index

		real(r16) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_real128_set(this,index,value)
		class(list_real128), intent(inout) :: this
		integer, intent(in) :: index

		real(r16), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_real128_clear(this)
		class(list_real128), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_real128_size(this)
		class(list_real128), intent(in) :: this

		list_real128_size = this%used
	end function

	pure logical function list_real128_is_empty(this)
		class(list_real128), intent(in) :: this

		list_real128_is_empty = this%used == 0
	end function

	pure integer function list_real128_capacity(this)
		class(list_real128), intent(in) :: this

		if (allocated(this%items)) then
			list_real128_capacity = size(this%items)
		else
			list_real128_capacity = 0
		end if
	end function

	subroutine list_real128_grow(this)
		class(list_real128), intent(inout) :: this
!private

		real(r16), allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_real128_get_iterator(this) result(it)
		class(list_real128), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_real128_iterator :: it)
		select type (it)
		type is (list_real128_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_real128_iterator_move_next(this)
		class(list_real128_iterator), target, intent(inout) :: this

		list_real128_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_real128_iterator_move_next = .true.
	end function

	subroutine list_real128_iterator_reset(this)
		class(list_real128_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_real128_iterator_assign(lhs,rhs)
		class(list_real128_iterator), intent(out) :: lhs
		type(list_real128_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_real128_iterator_finalize(this)
		type(list_real128_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_real128_finalize(this)
		type(list_real128), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

#endif

module collections_list_complex32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: list_complex32_iterator
	private
		class(list_complex32), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_complex32_iterator_move_next
		procedure, pass(this), public :: reset     => list_complex32_iterator_reset
		procedure, pass(lhs), private :: assign => list_complex32_iterator_assign
		generic :: assignment(=) => assign
		final :: list_complex32_iterator_finalize
	end type

	type, extends(iterable), public :: list_complex32
	private

		complex(r4), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_complex32_add
		procedure, pass(this), public :: insert       => list_complex32_insert
		procedure, pass(this), public :: remove       => list_complex32_remove
		procedure, pass(this), public :: remove_at    => list_complex32_remove_at
		procedure, pass(this), public :: contains     => list_complex32_contains
		procedure, pass(this), public :: at           => list_complex32_at
		procedure, pass(this), public :: get          => list_complex32_get
		procedure, pass(this), public :: set          => list_complex32_set
		procedure, pass(this), public :: clear        => list_complex32_clear
		procedure, pass(this), public :: size         => list_complex32_size
		procedure, pass(this), public :: is_empty     => list_complex32_is_empty
		procedure, pass(this), public :: capacity     => list_complex32_capacity
		procedure, pass(this), public :: get_iterator => list_complex32_get_iterator
		final :: list_complex32_finalize
	end type

	interface add
		module procedure :: list_complex32_add
	end interface

	interface insert
		module procedure :: list_complex32_insert
	end interface

	interface remove
		module procedure :: list_complex32_remove
	end interface

	interface remove_at
		module procedure :: list_complex32_remove_at
	end interface

	interface contains
		module procedure :: list_complex32_contains
	end interface

	interface at
		module procedure :: list_complex32_at
	end interface

	interface get
		module procedure :: list_complex32_get
	end interface

	interface set
		module procedure :: list_complex32_set
	end interface

	interface clear
		module procedure :: list_complex32_clear
	end interface

	interface size
		module procedure :: list_complex32_size
	end interface

	interface is_empty
		module procedure :: list_complex32_is_empty
	end interface

	interface capacity
		module procedure :: list_complex32_capacity
	end interface

	interface get_iterator
		module procedure :: list_complex32_get_iterator
	end interface

	interface list_complex32
		module procedure :: list_complex32_from_array
		module procedure :: list_complex32_from_iterable
	end interface

contains

	function list_complex32_from_array(values) result(this)

		complex(r4), intent(in) :: values(:)

		type(list_complex32) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_complex32_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_complex32) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r4))
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_complex32_add(this,value)
		class(list_complex32), intent(inout) :: this

		complex(r4), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_complex32_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_complex32_insert(this,index,value)
		class(list_complex32), intent(inout) :: this
		integer, intent(in) :: index

		complex(r4), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_complex32_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_complex32_remove(this,value)
		class(list_complex32), intent(inout) :: this

		complex(r4), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_complex32_remove_at(this,index)
		class(list_complex32), intent(inout) :: this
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

	logical function list_complex32_contains(this,value)
		class(list_complex32), intent(in) :: this

		complex(r4), intent(in) :: value

!private
		integer :: i

		list_complex32_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				list_complex32_contains = .true.
				return
			end if
		end do
	end function

	function list_complex32_at(this,index) result(value)
		class(list_complex32), target, intent(in) :: this
		integer, intent(in) :: index
		complex(r4), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_complex32_get(this,index) result(value)
		class(list_complex32), intent(in) :: this
		integer, intent(in) :: index

		complex(r4) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_complex32_set(this,index,value)
		class(list_complex32), intent(inout) :: this
		integer, intent(in) :: index

		complex(r4), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_complex32_clear(this)
		class(list_complex32), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_complex32_size(this)
		class(list_complex32), intent(in) :: this

		list_complex32_size = this%used
	end function

	pure logical function list_complex32_is_empty(this)
		class(list_complex32), intent(in) :: this

		list_complex32_is_empty = this%used == 0
	end function

	pure integer function list_complex32_capacity(this)
		class(list_complex32), intent(in) :: this

		if (allocated(this%items)) then
			list_complex32_capacity = size(this%items)
		else
			list_complex32_capacity = 0
		end if
	end function

	subroutine list_complex32_grow(this)
		class(list_complex32), intent(inout) :: this
!private

		complex(r4), allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_complex32_get_iterator(this) result(it)
		class(list_complex32), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_complex32_iterator :: it)
		select type (it)
		type is (list_complex32_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_complex32_iterator_move_next(this)
		class(list_complex32_iterator), target, intent(inout) :: this

		list_complex32_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_complex32_iterator_move_next = .true.
	end function

	subroutine list_complex32_iterator_reset(this)
		class(list_complex32_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_complex32_iterator_assign(lhs,rhs)
		class(list_complex32_iterator), intent(out) :: lhs
		type(list_complex32_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_complex32_iterator_finalize(this)
		type(list_complex32_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_complex32_finalize(this)
		type(list_complex32), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_list_complex64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: list_complex64_iterator
	private
		class(list_complex64), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_complex64_iterator_move_next
		procedure, pass(this), public :: reset     => list_complex64_iterator_reset
		procedure, pass(lhs), private :: assign => list_complex64_iterator_assign
		generic :: assignment(=) => assign
		final :: list_complex64_iterator_finalize
	end type

	type, extends(iterable), public :: list_complex64
	private

		complex(r8), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_complex64_add
		procedure, pass(this), public :: insert       => list_complex64_insert
		procedure, pass(this), public :: remove       => list_complex64_remove
		procedure, pass(this), public :: remove_at    => list_complex64_remove_at
		procedure, pass(this), public :: contains     => list_complex64_contains
		procedure, pass(this), public :: at           => list_complex64_at
		procedure, pass(this), public :: get          => list_complex64_get
		procedure, pass(this), public :: set          => list_complex64_set
		procedure, pass(this), public :: clear        => list_complex64_clear
		procedure, pass(this), public :: size         => list_complex64_size
		procedure, pass(this), public :: is_empty     => list_complex64_is_empty
		procedure, pass(this), public :: capacity     => list_complex64_capacity
		procedure, pass(this), public :: get_iterator => list_complex64_get_iterator
		final :: list_complex64_finalize
	end type

	interface add
		module procedure :: list_complex64_add
	end interface

	interface insert
		module procedure :: list_complex64_insert
	end interface

	interface remove
		module procedure :: list_complex64_remove
	end interface

	interface remove_at
		module procedure :: list_complex64_remove_at
	end interface

	interface contains
		module procedure :: list_complex64_contains
	end interface

	interface at
		module procedure :: list_complex64_at
	end interface

	interface get
		module procedure :: list_complex64_get
	end interface

	interface set
		module procedure :: list_complex64_set
	end interface

	interface clear
		module procedure :: list_complex64_clear
	end interface

	interface size
		module procedure :: list_complex64_size
	end interface

	interface is_empty
		module procedure :: list_complex64_is_empty
	end interface

	interface capacity
		module procedure :: list_complex64_capacity
	end interface

	interface get_iterator
		module procedure :: list_complex64_get_iterator
	end interface

	interface list_complex64
		module procedure :: list_complex64_from_array
		module procedure :: list_complex64_from_iterable
	end interface

contains

	function list_complex64_from_array(values) result(this)

		complex(r8), intent(in) :: values(:)

		type(list_complex64) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_complex64_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_complex64) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r8))
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_complex64_add(this,value)
		class(list_complex64), intent(inout) :: this

		complex(r8), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_complex64_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_complex64_insert(this,index,value)
		class(list_complex64), intent(inout) :: this
		integer, intent(in) :: index

		complex(r8), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_complex64_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_complex64_remove(this,value)
		class(list_complex64), intent(inout) :: this

		complex(r8), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_complex64_remove_at(this,index)
		class(list_complex64), intent(inout) :: this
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

	logical function list_complex64_contains(this,value)
		class(list_complex64), intent(in) :: this

		complex(r8), intent(in) :: value

!private
		integer :: i

		list_complex64_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				list_complex64_contains = .true.
				return
			end if
		end do
	end function

	function list_complex64_at(this,index) result(value)
		class(list_complex64), target, intent(in) :: this
		integer, intent(in) :: index
		complex(r8), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_complex64_get(this,index) result(value)
		class(list_complex64), intent(in) :: this
		integer, intent(in) :: index

		complex(r8) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_complex64_set(this,index,value)
		class(list_complex64), intent(inout) :: this
		integer, intent(in) :: index

		complex(r8), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_complex64_clear(this)
		class(list_complex64), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_complex64_size(this)
		class(list_complex64), intent(in) :: this

		list_complex64_size = this%used
	end function

	pure logical function list_complex64_is_empty(this)
		class(list_complex64), intent(in) :: this

		list_complex64_is_empty = this%used == 0
	end function

	pure integer function list_complex64_capacity(this)
		class(list_complex64), intent(in) :: this

		if (allocated(this%items)) then
			list_complex64_capacity = size(this%items)
		else
			list_complex64_capacity = 0
		end if
	end function

	subroutine list_complex64_grow(this)
		class(list_complex64), intent(inout) :: this
!private

		complex(r8), allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_complex64_get_iterator(this) result(it)
		class(list_complex64), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_complex64_iterator :: it)
		select type (it)
		type is (list_complex64_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_complex64_iterator_move_next(this)
		class(list_complex64_iterator), target, intent(inout) :: this

		list_complex64_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_complex64_iterator_move_next = .true.
	end function

	subroutine list_complex64_iterator_reset(this)
		class(list_complex64_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_complex64_iterator_assign(lhs,rhs)
		class(list_complex64_iterator), intent(out) :: lhs
		type(list_complex64_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_complex64_iterator_finalize(this)
		type(list_complex64_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_complex64_finalize(this)
		type(list_complex64), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

#ifdef _R16

module collections_list_complex128
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: list_complex128_iterator
	private
		class(list_complex128), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_complex128_iterator_move_next
		procedure, pass(this), public :: reset     => list_complex128_iterator_reset
		procedure, pass(lhs), private :: assign => list_complex128_iterator_assign
		generic :: assignment(=) => assign
		final :: list_complex128_iterator_finalize
	end type

	type, extends(iterable), public :: list_complex128
	private

		complex(r16), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_complex128_add
		procedure, pass(this), public :: insert       => list_complex128_insert
		procedure, pass(this), public :: remove       => list_complex128_remove
		procedure, pass(this), public :: remove_at    => list_complex128_remove_at
		procedure, pass(this), public :: contains     => list_complex128_contains
		procedure, pass(this), public :: at           => list_complex128_at
		procedure, pass(this), public :: get          => list_complex128_get
		procedure, pass(this), public :: set          => list_complex128_set
		procedure, pass(this), public :: clear        => list_complex128_clear
		procedure, pass(this), public :: size         => list_complex128_size
		procedure, pass(this), public :: is_empty     => list_complex128_is_empty
		procedure, pass(this), public :: capacity     => list_complex128_capacity
		procedure, pass(this), public :: get_iterator => list_complex128_get_iterator
		final :: list_complex128_finalize
	end type

	interface add
		module procedure :: list_complex128_add
	end interface

	interface insert
		module procedure :: list_complex128_insert
	end interface

	interface remove
		module procedure :: list_complex128_remove
	end interface

	interface remove_at
		module procedure :: list_complex128_remove_at
	end interface

	interface contains
		module procedure :: list_complex128_contains
	end interface

	interface at
		module procedure :: list_complex128_at
	end interface

	interface get
		module procedure :: list_complex128_get
	end interface

	interface set
		module procedure :: list_complex128_set
	end interface

	interface clear
		module procedure :: list_complex128_clear
	end interface

	interface size
		module procedure :: list_complex128_size
	end interface

	interface is_empty
		module procedure :: list_complex128_is_empty
	end interface

	interface capacity
		module procedure :: list_complex128_capacity
	end interface

	interface get_iterator
		module procedure :: list_complex128_get_iterator
	end interface

	interface list_complex128
		module procedure :: list_complex128_from_array
		module procedure :: list_complex128_from_iterable
	end interface

contains

	function list_complex128_from_array(values) result(this)

		complex(r16), intent(in) :: values(:)

		type(list_complex128) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_complex128_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_complex128) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (complex(r16))
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_complex128_add(this,value)
		class(list_complex128), intent(inout) :: this

		complex(r16), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_complex128_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_complex128_insert(this,index,value)
		class(list_complex128), intent(inout) :: this
		integer, intent(in) :: index

		complex(r16), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_complex128_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_complex128_remove(this,value)
		class(list_complex128), intent(inout) :: this

		complex(r16), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_complex128_remove_at(this,index)
		class(list_complex128), intent(inout) :: this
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

	logical function list_complex128_contains(this,value)
		class(list_complex128), intent(in) :: this

		complex(r16), intent(in) :: value

!private
		integer :: i

		list_complex128_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) == (value))) then

				list_complex128_contains = .true.
				return
			end if
		end do
	end function

	function list_complex128_at(this,index) result(value)
		class(list_complex128), target, intent(in) :: this
		integer, intent(in) :: index
		complex(r16), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_complex128_get(this,index) result(value)
		class(list_complex128), intent(in) :: this
		integer, intent(in) :: index

		complex(r16) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_complex128_set(this,index,value)
		class(list_complex128), intent(inout) :: this
		integer, intent(in) :: index

		complex(r16), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_complex128_clear(this)
		class(list_complex128), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_complex128_size(this)
		class(list_complex128), intent(in) :: this

		list_complex128_size = this%used
	end function

	pure logical function list_complex128_is_empty(this)
		class(list_complex128), intent(in) :: this

		list_complex128_is_empty = this%used == 0
	end function

	pure integer function list_complex128_capacity(this)
		class(list_complex128), intent(in) :: this

		if (allocated(this%items)) then
			list_complex128_capacity = size(this%items)
		else
			list_complex128_capacity = 0
		end if
	end function

	subroutine list_complex128_grow(this)
		class(list_complex128), intent(inout) :: this
!private

		complex(r16), allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_complex128_get_iterator(this) result(it)
		class(list_complex128), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_complex128_iterator :: it)
		select type (it)
		type is (list_complex128_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_complex128_iterator_move_next(this)
		class(list_complex128_iterator), target, intent(inout) :: this

		list_complex128_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_complex128_iterator_move_next = .true.
	end function

	subroutine list_complex128_iterator_reset(this)
		class(list_complex128_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_complex128_iterator_assign(lhs,rhs)
		class(list_complex128_iterator), intent(out) :: lhs
		type(list_complex128_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_complex128_iterator_finalize(this)
		type(list_complex128_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_complex128_finalize(this)
		type(list_complex128), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

#endif

module collections_list_logical
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, extends(iterator), public :: list_logical_iterator
	private
		class(list_logical), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_logical_iterator_move_next
		procedure, pass(this), public :: reset     => list_logical_iterator_reset
		procedure, pass(lhs), private :: assign => list_logical_iterator_assign
		generic :: assignment(=) => assign
		final :: list_logical_iterator_finalize
	end type

	type, extends(iterable), public :: list_logical
	private

		logical, allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_logical_add
		procedure, pass(this), public :: insert       => list_logical_insert
		procedure, pass(this), public :: remove       => list_logical_remove
		procedure, pass(this), public :: remove_at    => list_logical_remove_at
		procedure, pass(this), public :: contains     => list_logical_contains
		procedure, pass(this), public :: at           => list_logical_at
		procedure, pass(this), public :: get          => list_logical_get
		procedure, pass(this), public :: set          => list_logical_set
		procedure, pass(this), public :: clear        => list_logical_clear
		procedure, pass(this), public :: size         => list_logical_size
		procedure, pass(this), public :: is_empty     => list_logical_is_empty
		procedure, pass(this), public :: capacity     => list_logical_capacity
		procedure, pass(this), public :: get_iterator => list_logical_get_iterator
		final :: list_logical_finalize
	end type

	interface add
		module procedure :: list_logical_add
	end interface

	interface insert
		module procedure :: list_logical_insert
	end interface

	interface remove
		module procedure :: list_logical_remove
	end interface

	interface remove_at
		module procedure :: list_logical_remove_at
	end interface

	interface contains
		module procedure :: list_logical_contains
	end interface

	interface at
		module procedure :: list_logical_at
	end interface

	interface get
		module procedure :: list_logical_get
	end interface

	interface set
		module procedure :: list_logical_set
	end interface

	interface clear
		module procedure :: list_logical_clear
	end interface

	interface size
		module procedure :: list_logical_size
	end interface

	interface is_empty
		module procedure :: list_logical_is_empty
	end interface

	interface capacity
		module procedure :: list_logical_capacity
	end interface

	interface get_iterator
		module procedure :: list_logical_get_iterator
	end interface

	interface list_logical
		module procedure :: list_logical_from_array
		module procedure :: list_logical_from_iterable
	end interface

contains

	function list_logical_from_array(values) result(this)

		logical, intent(in) :: values(:)

		type(list_logical) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_logical_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_logical) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (logical)
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_logical_add(this,value)
		class(list_logical), intent(inout) :: this

		logical, intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_logical_grow(this)
		end if

		this%used = this%used + 1

		this%items(this%used) = value

	end subroutine

	subroutine list_logical_insert(this,index,value)
		class(list_logical), intent(inout) :: this
		integer, intent(in) :: index

		logical, intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_logical_grow(this)
		end if

		if (index <= this%used) then
			this%items(index+1:this%used+1) = this%items(index:this%used)
		end if
		this%items(index) = value

		this%used = this%used + 1
	end subroutine

	subroutine list_logical_remove(this,value)
		class(list_logical), intent(inout) :: this

		logical, intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)) .eqv. (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_logical_remove_at(this,index)
		class(list_logical), intent(inout) :: this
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

	logical function list_logical_contains(this,value)
		class(list_logical), intent(in) :: this

		logical, intent(in) :: value

!private
		integer :: i

		list_logical_contains = .false.

		do i = 1,this%used

			if (((this%items(i)) .eqv. (value))) then

				list_logical_contains = .true.
				return
			end if
		end do
	end function

	function list_logical_at(this,index) result(value)
		class(list_logical), target, intent(in) :: this
		integer, intent(in) :: index
		logical, pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)

	end function

	function list_logical_get(this,index) result(value)
		class(list_logical), intent(in) :: this
		integer, intent(in) :: index

		logical :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value = this%items(index)

	end function

	subroutine list_logical_set(this,index,value)
		class(list_logical), intent(inout) :: this
		integer, intent(in) :: index

		logical, intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		this%items(index) = value

	end subroutine

	subroutine list_logical_clear(this)
		class(list_logical), intent(inout) :: this

		this%used = 0
	end subroutine

	pure integer function list_logical_size(this)
		class(list_logical), intent(in) :: this

		list_logical_size = this%used
	end function

	pure logical function list_logical_is_empty(this)
		class(list_logical), intent(in) :: this

		list_logical_is_empty = this%used == 0
	end function

	pure integer function list_logical_capacity(this)
		class(list_logical), intent(in) :: this

		if (allocated(this%items)) then
			list_logical_capacity = size(this%items)
		else
			list_logical_capacity = 0
		end if
	end function

	subroutine list_logical_grow(this)
		class(list_logical), intent(inout) :: this
!private

		logical, allocatable :: old(:)

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		if (this%used > 0) then
			this%items(1:this%used) = old(1:this%used)
		end if

	end subroutine

	function list_logical_get_iterator(this) result(it)
		class(list_logical), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_logical_iterator :: it)
		select type (it)
		type is (list_logical_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_logical_iterator_move_next(this)
		class(list_logical_iterator), target, intent(inout) :: this

		list_logical_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)

		list_logical_iterator_move_next = .true.
	end function

	subroutine list_logical_iterator_reset(this)
		class(list_logical_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_logical_iterator_assign(lhs,rhs)
		class(list_logical_iterator), intent(out) :: lhs
		type(list_logical_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_logical_iterator_finalize(this)
		type(list_logical_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_logical_finalize(this)
		type(list_logical), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_list_string
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: list_string_item
		character(:), allocatable :: value
	end type

	type, extends(iterator), public :: list_string_iterator
	private
		class(list_string), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_string_iterator_move_next
		procedure, pass(this), public :: reset     => list_string_iterator_reset
		procedure, pass(lhs), private :: assign => list_string_iterator_assign
		generic :: assignment(=) => assign
		final :: list_string_iterator_finalize
	end type

	type, extends(iterable), public :: list_string
	private

		type(list_string_item), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_string_add
		procedure, pass(this), public :: insert       => list_string_insert
		procedure, pass(this), public :: remove       => list_string_remove
		procedure, pass(this), public :: remove_at    => list_string_remove_at
		procedure, pass(this), public :: contains     => list_string_contains
		procedure, pass(this), public :: at           => list_string_at
		procedure, pass(this), public :: get          => list_string_get
		procedure, pass(this), public :: set          => list_string_set
		procedure, pass(this), public :: clear        => list_string_clear
		procedure, pass(this), public :: size         => list_string_size
		procedure, pass(this), public :: is_empty     => list_string_is_empty
		procedure, pass(this), public :: capacity     => list_string_capacity
		procedure, pass(this), public :: get_iterator => list_string_get_iterator
		final :: list_string_finalize
	end type

	interface add
		module procedure :: list_string_add
	end interface

	interface insert
		module procedure :: list_string_insert
	end interface

	interface remove
		module procedure :: list_string_remove
	end interface

	interface remove_at
		module procedure :: list_string_remove_at
	end interface

	interface contains
		module procedure :: list_string_contains
	end interface

	interface at
		module procedure :: list_string_at
	end interface

	interface get
		module procedure :: list_string_get
	end interface

	interface set
		module procedure :: list_string_set
	end interface

	interface clear
		module procedure :: list_string_clear
	end interface

	interface size
		module procedure :: list_string_size
	end interface

	interface is_empty
		module procedure :: list_string_is_empty
	end interface

	interface capacity
		module procedure :: list_string_capacity
	end interface

	interface get_iterator
		module procedure :: list_string_get_iterator
	end interface

	interface list_string
		module procedure :: list_string_from_array
		module procedure :: list_string_from_iterable
	end interface

contains

	function list_string_from_array(values) result(this)

		character(*), intent(in) :: values(:)

		type(list_string) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_string_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_string) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			type is (character(*))
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_string_add(this,value)
		class(list_string), intent(inout) :: this

		character(*), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_string_grow(this)
		end if

		this%used = this%used + 1

		allocate(this%items(this%used)%value, source=value)

	end subroutine

	subroutine list_string_insert(this,index,value)
		class(list_string), intent(inout) :: this
		integer, intent(in) :: index

		character(*), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_string_grow(this)
		end if

		do i = this%used,index,-1
			call move_alloc(this%items(i)%value, this%items(i+1)%value)
		end do

		allocate(this%items(index)%value, source=value)

		this%used = this%used + 1
	end subroutine

	subroutine list_string_remove(this,value)
		class(list_string), intent(inout) :: this

		character(*), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)%value) == (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_string_remove_at(this,index)
		class(list_string), intent(inout) :: this
		integer, intent(in) :: index
!private
		integer :: i

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (allocated(this%items(index)%value)) then
			deallocate(this%items(index)%value)
		end if

		do i = index,this%used-1
			call move_alloc(this%items(i+1)%value, this%items(i)%value)
		end do

		this%used = this%used - 1
	end subroutine

	logical function list_string_contains(this,value)
		class(list_string), intent(in) :: this

		character(*), intent(in) :: value

!private
		integer :: i

		list_string_contains = .false.

		do i = 1,this%used

			if (((this%items(i)%value) == (value))) then

				list_string_contains = .true.
				return
			end if
		end do
	end function

	function list_string_at(this,index) result(value)
		class(list_string), target, intent(in) :: this
		integer, intent(in) :: index
		character(:), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)%value

	end function

	function list_string_get(this,index) result(value)
		class(list_string), intent(in) :: this
		integer, intent(in) :: index

		character(:), allocatable :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(index)%value)
			allocate(value, source=item)
		end associate

	end function

	subroutine list_string_set(this,index,value)
		class(list_string), intent(inout) :: this
		integer, intent(in) :: index

		character(*), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (allocated(this%items(index)%value)) then
			deallocate(this%items(index)%value)
		end if

		allocate(this%items(index)%value, source=value)

	end subroutine

	subroutine list_string_clear(this)
		class(list_string), intent(inout) :: this

!private
		integer :: i

		do i = 1,this%used
			if (allocated(this%items(i)%value)) deallocate(this%items(i)%value)
		end do

		this%used = 0
	end subroutine

	pure integer function list_string_size(this)
		class(list_string), intent(in) :: this

		list_string_size = this%used
	end function

	pure logical function list_string_is_empty(this)
		class(list_string), intent(in) :: this

		list_string_is_empty = this%used == 0
	end function

	pure integer function list_string_capacity(this)
		class(list_string), intent(in) :: this

		if (allocated(this%items)) then
			list_string_capacity = size(this%items)
		else
			list_string_capacity = 0
		end if
	end function

	subroutine list_string_grow(this)
		class(list_string), intent(inout) :: this
!private

		type(list_string_item), allocatable :: old(:)
		integer :: i

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		do i = 1,this%used
			call move_alloc(old(i)%value, this%items(i)%value)
		end do

	end subroutine

	function list_string_get_iterator(this) result(it)
		class(list_string), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_string_iterator :: it)
		select type (it)
		type is (list_string_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_string_iterator_move_next(this)
		class(list_string_iterator), target, intent(inout) :: this

		list_string_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)%value

		list_string_iterator_move_next = .true.
	end function

	subroutine list_string_iterator_reset(this)
		class(list_string_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_string_iterator_assign(lhs,rhs)
		class(list_string_iterator), intent(out) :: lhs
		type(list_string_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_string_iterator_finalize(this)
		type(list_string_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_string_finalize(this)
		type(list_string), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_list_equatable
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: list_equatable_item
		class(equatable), allocatable :: value
	end type

	type, extends(iterator), public :: list_equatable_iterator
	private
		class(list_equatable), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_equatable_iterator_move_next
		procedure, pass(this), public :: reset     => list_equatable_iterator_reset
		procedure, pass(lhs), private :: assign => list_equatable_iterator_assign
		generic :: assignment(=) => assign
		final :: list_equatable_iterator_finalize
	end type

	type, extends(iterable), public :: list_equatable
	private

		type(list_equatable_item), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_equatable_add
		procedure, pass(this), public :: insert       => list_equatable_insert
		procedure, pass(this), public :: remove       => list_equatable_remove
		procedure, pass(this), public :: remove_at    => list_equatable_remove_at
		procedure, pass(this), public :: contains     => list_equatable_contains
		procedure, pass(this), public :: at           => list_equatable_at
		procedure, pass(this), public :: get          => list_equatable_get
		procedure, pass(this), public :: set          => list_equatable_set
		procedure, pass(this), public :: clear        => list_equatable_clear
		procedure, pass(this), public :: size         => list_equatable_size
		procedure, pass(this), public :: is_empty     => list_equatable_is_empty
		procedure, pass(this), public :: capacity     => list_equatable_capacity
		procedure, pass(this), public :: get_iterator => list_equatable_get_iterator
		final :: list_equatable_finalize
	end type

	interface add
		module procedure :: list_equatable_add
	end interface

	interface insert
		module procedure :: list_equatable_insert
	end interface

	interface remove
		module procedure :: list_equatable_remove
	end interface

	interface remove_at
		module procedure :: list_equatable_remove_at
	end interface

	interface contains
		module procedure :: list_equatable_contains
	end interface

	interface at
		module procedure :: list_equatable_at
	end interface

	interface get
		module procedure :: list_equatable_get
	end interface

	interface set
		module procedure :: list_equatable_set
	end interface

	interface clear
		module procedure :: list_equatable_clear
	end interface

	interface size
		module procedure :: list_equatable_size
	end interface

	interface is_empty
		module procedure :: list_equatable_is_empty
	end interface

	interface capacity
		module procedure :: list_equatable_capacity
	end interface

	interface get_iterator
		module procedure :: list_equatable_get_iterator
	end interface

	interface list_equatable
		module procedure :: list_equatable_from_array
		module procedure :: list_equatable_from_iterable
	end interface

contains

	function list_equatable_from_array(values) result(this)

		class(equatable), intent(in) :: values(:)

		type(list_equatable) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_equatable_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_equatable) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			class is (equatable)
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_equatable_add(this,value)
		class(list_equatable), intent(inout) :: this

		class(equatable), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_equatable_grow(this)
		end if

		this%used = this%used + 1

		allocate(this%items(this%used)%value, source=value)

	end subroutine

	subroutine list_equatable_insert(this,index,value)
		class(list_equatable), intent(inout) :: this
		integer, intent(in) :: index

		class(equatable), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_equatable_grow(this)
		end if

		do i = this%used,index,-1
			call move_alloc(this%items(i)%value, this%items(i+1)%value)
		end do

		allocate(this%items(index)%value, source=value)

		this%used = this%used + 1
	end subroutine

	subroutine list_equatable_remove(this,value)
		class(list_equatable), intent(inout) :: this

		class(equatable), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)%value) .equals. (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_equatable_remove_at(this,index)
		class(list_equatable), intent(inout) :: this
		integer, intent(in) :: index
!private
		integer :: i

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (allocated(this%items(index)%value)) then
			deallocate(this%items(index)%value)
		end if

		do i = index,this%used-1
			call move_alloc(this%items(i+1)%value, this%items(i)%value)
		end do

		this%used = this%used - 1
	end subroutine

	logical function list_equatable_contains(this,value)
		class(list_equatable), intent(in) :: this

		class(equatable), intent(in) :: value

!private
		integer :: i

		list_equatable_contains = .false.

		do i = 1,this%used

			if (((this%items(i)%value) .equals. (value))) then

				list_equatable_contains = .true.
				return
			end if
		end do
	end function

	function list_equatable_at(this,index) result(value)
		class(list_equatable), target, intent(in) :: this
		integer, intent(in) :: index
		class(equatable), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)%value

	end function

	function list_equatable_get(this,index) result(value)
		class(list_equatable), intent(in) :: this
		integer, intent(in) :: index

		class(equatable), allocatable :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(index)%value)
			allocate(value, source=item)
		end associate

	end function

	subroutine list_equatable_set(this,index,value)
		class(list_equatable), intent(inout) :: this
		integer, intent(in) :: index

		class(equatable), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (allocated(this%items(index)%value)) then
			deallocate(this%items(index)%value)
		end if

		allocate(this%items(index)%value, source=value)

	end subroutine

	subroutine list_equatable_clear(this)
		class(list_equatable), intent(inout) :: this

!private
		integer :: i

		do i = 1,this%used
			if (allocated(this%items(i)%value)) deallocate(this%items(i)%value)
		end do

		this%used = 0
	end subroutine

	pure integer function list_equatable_size(this)
		class(list_equatable), intent(in) :: this

		list_equatable_size = this%used
	end function

	pure logical function list_equatable_is_empty(this)
		class(list_equatable), intent(in) :: this

		list_equatable_is_empty = this%used == 0
	end function

	pure integer function list_equatable_capacity(this)
		class(list_equatable), intent(in) :: this

		if (allocated(this%items)) then
			list_equatable_capacity = size(this%items)
		else
			list_equatable_capacity = 0
		end if
	end function

	subroutine list_equatable_grow(this)
		class(list_equatable), intent(inout) :: this
!private

		type(list_equatable_item), allocatable :: old(:)
		integer :: i

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		do i = 1,this%used
			call move_alloc(old(i)%value, this%items(i)%value)
		end do

	end subroutine

	function list_equatable_get_iterator(this) result(it)
		class(list_equatable), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_equatable_iterator :: it)
		select type (it)
		type is (list_equatable_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_equatable_iterator_move_next(this)
		class(list_equatable_iterator), target, intent(inout) :: this

		list_equatable_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)%value

		list_equatable_iterator_move_next = .true.
	end function

	subroutine list_equatable_iterator_reset(this)
		class(list_equatable_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_equatable_iterator_assign(lhs,rhs)
		class(list_equatable_iterator), intent(out) :: lhs
		type(list_equatable_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_equatable_iterator_finalize(this)
		type(list_equatable_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_equatable_finalize(this)
		type(list_equatable), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_list_object
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: list_object_item
		class(object), allocatable :: value
	end type

	type, extends(iterator), public :: list_object_iterator
	private
		class(list_object), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_object_iterator_move_next
		procedure, pass(this), public :: reset     => list_object_iterator_reset
		procedure, pass(lhs), private :: assign => list_object_iterator_assign
		generic :: assignment(=) => assign
		final :: list_object_iterator_finalize
	end type

	type, extends(iterable), public :: list_object
	private

		type(list_object_item), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_object_add
		procedure, pass(this), public :: insert       => list_object_insert
		procedure, pass(this), public :: remove       => list_object_remove
		procedure, pass(this), public :: remove_at    => list_object_remove_at
		procedure, pass(this), public :: contains     => list_object_contains
		procedure, pass(this), public :: at           => list_object_at
		procedure, pass(this), public :: get          => list_object_get
		procedure, pass(this), public :: set          => list_object_set
		procedure, pass(this), public :: clear        => list_object_clear
		procedure, pass(this), public :: size         => list_object_size
		procedure, pass(this), public :: is_empty     => list_object_is_empty
		procedure, pass(this), public :: capacity     => list_object_capacity
		procedure, pass(this), public :: get_iterator => list_object_get_iterator
		final :: list_object_finalize
	end type

	interface add
		module procedure :: list_object_add
	end interface

	interface insert
		module procedure :: list_object_insert
	end interface

	interface remove
		module procedure :: list_object_remove
	end interface

	interface remove_at
		module procedure :: list_object_remove_at
	end interface

	interface contains
		module procedure :: list_object_contains
	end interface

	interface at
		module procedure :: list_object_at
	end interface

	interface get
		module procedure :: list_object_get
	end interface

	interface set
		module procedure :: list_object_set
	end interface

	interface clear
		module procedure :: list_object_clear
	end interface

	interface size
		module procedure :: list_object_size
	end interface

	interface is_empty
		module procedure :: list_object_is_empty
	end interface

	interface capacity
		module procedure :: list_object_capacity
	end interface

	interface get_iterator
		module procedure :: list_object_get_iterator
	end interface

	interface list_object
		module procedure :: list_object_from_array
		module procedure :: list_object_from_iterable
	end interface

contains

	function list_object_from_array(values) result(this)

		class(object), intent(in) :: values(:)

		type(list_object) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_object_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_object) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			select type (value => it%current)
			class is (object)
				call this%add(value)
			class default
				error stop "LIST_TYPE_NAME(T)" // &
					": incompatible iterable element type"
			end select

		end do
	end function

	subroutine list_object_add(this,value)
		class(list_object), intent(inout) :: this

		class(object), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_object_grow(this)
		end if

		this%used = this%used + 1

		allocate(this%items(this%used)%value, source=value)

	end subroutine

	subroutine list_object_insert(this,index,value)
		class(list_object), intent(inout) :: this
		integer, intent(in) :: index

		class(object), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_object_grow(this)
		end if

		do i = this%used,index,-1
			call move_alloc(this%items(i)%value, this%items(i+1)%value)
		end do

		allocate(this%items(index)%value, source=value)

		this%used = this%used + 1
	end subroutine

	subroutine list_object_remove(this,value)
		class(list_object), intent(inout) :: this

		class(object), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)%value) .equals. (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_object_remove_at(this,index)
		class(list_object), intent(inout) :: this
		integer, intent(in) :: index
!private
		integer :: i

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (allocated(this%items(index)%value)) then
			deallocate(this%items(index)%value)
		end if

		do i = index,this%used-1
			call move_alloc(this%items(i+1)%value, this%items(i)%value)
		end do

		this%used = this%used - 1
	end subroutine

	logical function list_object_contains(this,value)
		class(list_object), intent(in) :: this

		class(object), intent(in) :: value

!private
		integer :: i

		list_object_contains = .false.

		do i = 1,this%used

			if (((this%items(i)%value) .equals. (value))) then

				list_object_contains = .true.
				return
			end if
		end do
	end function

	function list_object_at(this,index) result(value)
		class(list_object), target, intent(in) :: this
		integer, intent(in) :: index
		class(object), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)%value

	end function

	function list_object_get(this,index) result(value)
		class(list_object), intent(in) :: this
		integer, intent(in) :: index

		class(object), allocatable :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(index)%value)
			allocate(value, source=item)
		end associate

	end function

	subroutine list_object_set(this,index,value)
		class(list_object), intent(inout) :: this
		integer, intent(in) :: index

		class(object), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (allocated(this%items(index)%value)) then
			deallocate(this%items(index)%value)
		end if

		allocate(this%items(index)%value, source=value)

	end subroutine

	subroutine list_object_clear(this)
		class(list_object), intent(inout) :: this

!private
		integer :: i

		do i = 1,this%used
			if (allocated(this%items(i)%value)) deallocate(this%items(i)%value)
		end do

		this%used = 0
	end subroutine

	pure integer function list_object_size(this)
		class(list_object), intent(in) :: this

		list_object_size = this%used
	end function

	pure logical function list_object_is_empty(this)
		class(list_object), intent(in) :: this

		list_object_is_empty = this%used == 0
	end function

	pure integer function list_object_capacity(this)
		class(list_object), intent(in) :: this

		if (allocated(this%items)) then
			list_object_capacity = size(this%items)
		else
			list_object_capacity = 0
		end if
	end function

	subroutine list_object_grow(this)
		class(list_object), intent(inout) :: this
!private

		type(list_object_item), allocatable :: old(:)
		integer :: i

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		do i = 1,this%used
			call move_alloc(old(i)%value, this%items(i)%value)
		end do

	end subroutine

	function list_object_get_iterator(this) result(it)
		class(list_object), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_object_iterator :: it)
		select type (it)
		type is (list_object_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_object_iterator_move_next(this)
		class(list_object_iterator), target, intent(inout) :: this

		list_object_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)%value

		list_object_iterator_move_next = .true.
	end function

	subroutine list_object_iterator_reset(this)
		class(list_object_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_object_iterator_assign(lhs,rhs)
		class(list_object_iterator), intent(out) :: lhs
		type(list_object_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_object_iterator_finalize(this)
		type(list_object_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_object_finalize(this)
		type(list_object), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_list_any
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable, operator(.equals.)
	use collections_iterator, only : iterator
	use collections_iterable, only: iterable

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

	type, private :: list_any_item
		class(*), allocatable :: value
	end type

	type, extends(iterator), public :: list_any_iterator
	private
		class(list_any), pointer :: list => null()
		integer :: index = 0
	contains
		procedure, pass(this), public :: move_next => list_any_iterator_move_next
		procedure, pass(this), public :: reset     => list_any_iterator_reset
		procedure, pass(lhs), private :: assign => list_any_iterator_assign
		generic :: assignment(=) => assign
		final :: list_any_iterator_finalize
	end type

	type, extends(iterable), public :: list_any
	private

		type(list_any_item), allocatable :: items(:)

		integer :: used = 0
	contains
		procedure, pass(this), public :: add          => list_any_add
		procedure, pass(this), public :: insert       => list_any_insert
		procedure, pass(this), public :: remove       => list_any_remove
		procedure, pass(this), public :: remove_at    => list_any_remove_at
		procedure, pass(this), public :: contains     => list_any_contains
		procedure, pass(this), public :: at           => list_any_at
		procedure, pass(this), public :: get          => list_any_get
		procedure, pass(this), public :: set          => list_any_set
		procedure, pass(this), public :: clear        => list_any_clear
		procedure, pass(this), public :: size         => list_any_size
		procedure, pass(this), public :: is_empty     => list_any_is_empty
		procedure, pass(this), public :: capacity     => list_any_capacity
		procedure, pass(this), public :: get_iterator => list_any_get_iterator
		final :: list_any_finalize
	end type

	interface add
		module procedure :: list_any_add
	end interface

	interface insert
		module procedure :: list_any_insert
	end interface

	interface remove
		module procedure :: list_any_remove
	end interface

	interface remove_at
		module procedure :: list_any_remove_at
	end interface

	interface contains
		module procedure :: list_any_contains
	end interface

	interface at
		module procedure :: list_any_at
	end interface

	interface get
		module procedure :: list_any_get
	end interface

	interface set
		module procedure :: list_any_set
	end interface

	interface clear
		module procedure :: list_any_clear
	end interface

	interface size
		module procedure :: list_any_size
	end interface

	interface is_empty
		module procedure :: list_any_is_empty
	end interface

	interface capacity
		module procedure :: list_any_capacity
	end interface

	interface get_iterator
		module procedure :: list_any_get_iterator
	end interface

	interface list_any
		module procedure :: list_any_from_array
		module procedure :: list_any_from_iterable
	end interface

contains

	function list_any_from_array(values) result(this)

		class(*), intent(in) :: values(:)

		type(list_any) :: this
		integer :: i

		do i = 1,size(values)
			call this%add(values(i))
		end do
	end function

	function list_any_from_iterable(source) result(this)
		class(iterable), intent(in) :: source
		type(list_any) :: this
		class(iterator), allocatable :: it

		it = source%get_iterator()

		do while (it%move_next())

			call this%add(it%current)

		end do
	end function

	subroutine list_any_add(this,value)
		class(list_any), intent(inout) :: this

		class(*), intent(in) :: value

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_any_grow(this)
		end if

		this%used = this%used + 1

		allocate(this%items(this%used)%value, source=value)

	end subroutine

	subroutine list_any_insert(this,index,value)
		class(list_any), intent(inout) :: this
		integer, intent(in) :: index

		class(*), intent(in) :: value

!private
		integer :: i

		if (index < 1 .or. index > this%used + 1) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (.not. allocated(this%items)) then
			allocate(this%items(8))
		else if (this%used == size(this%items)) then
			call list_any_grow(this)
		end if

		do i = this%used,index,-1
			call move_alloc(this%items(i)%value, this%items(i+1)%value)
		end do

		allocate(this%items(index)%value, source=value)

		this%used = this%used + 1
	end subroutine

	subroutine list_any_remove(this,value)
		class(list_any), intent(inout) :: this

		class(*), intent(in) :: value

!private
		integer :: i

		do i = 1,this%used

			if (((this%items(i)%value) .equals. (value))) then

				call this%remove_at(i)
				return
			end if
		end do
	end subroutine

	subroutine list_any_remove_at(this,index)
		class(list_any), intent(inout) :: this
		integer, intent(in) :: index
!private
		integer :: i

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (allocated(this%items(index)%value)) then
			deallocate(this%items(index)%value)
		end if

		do i = index,this%used-1
			call move_alloc(this%items(i+1)%value, this%items(i)%value)
		end do

		this%used = this%used - 1
	end subroutine

	logical function list_any_contains(this,value)
		class(list_any), intent(in) :: this

		class(*), intent(in) :: value

!private
		integer :: i

		list_any_contains = .false.

		do i = 1,this%used

			if (((this%items(i)%value) .equals. (value))) then

				list_any_contains = .true.
				return
			end if
		end do
	end function

	function list_any_at(this,index) result(value)
		class(list_any), target, intent(in) :: this
		integer, intent(in) :: index
		class(*), pointer :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		value => this%items(index)%value

	end function

	function list_any_get(this,index) result(value)
		class(list_any), intent(in) :: this
		integer, intent(in) :: index

		class(*), allocatable :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

! gfortran 15 crashes on source= with an array-element component under -fcheck=bounds
		associate (item => this%items(index)%value)
			allocate(value, source=item)
		end associate

	end function

	subroutine list_any_set(this,index,value)
		class(list_any), intent(inout) :: this
		integer, intent(in) :: index

		class(*), intent(in) :: value

		if (index < 1 .or. index > this%used) then
			error stop "LIST_TYPE_NAME(T)" // ": index out of bounds"
		end if

		if (allocated(this%items(index)%value)) then
			deallocate(this%items(index)%value)
		end if

		allocate(this%items(index)%value, source=value)

	end subroutine

	subroutine list_any_clear(this)
		class(list_any), intent(inout) :: this

!private
		integer :: i

		do i = 1,this%used
			if (allocated(this%items(i)%value)) deallocate(this%items(i)%value)
		end do

		this%used = 0
	end subroutine

	pure integer function list_any_size(this)
		class(list_any), intent(in) :: this

		list_any_size = this%used
	end function

	pure logical function list_any_is_empty(this)
		class(list_any), intent(in) :: this

		list_any_is_empty = this%used == 0
	end function

	pure integer function list_any_capacity(this)
		class(list_any), intent(in) :: this

		if (allocated(this%items)) then
			list_any_capacity = size(this%items)
		else
			list_any_capacity = 0
		end if
	end function

	subroutine list_any_grow(this)
		class(list_any), intent(inout) :: this
!private

		type(list_any_item), allocatable :: old(:)
		integer :: i

		integer :: new_capacity

		call move_alloc(this%items,old)

		new_capacity = max(8,2*size(old))

		allocate(this%items(new_capacity))

		do i = 1,this%used
			call move_alloc(old(i)%value, this%items(i)%value)
		end do

	end subroutine

	function list_any_get_iterator(this) result(it)
		class(list_any), target, intent(in) :: this
		class(iterator), allocatable :: it

		allocate(list_any_iterator :: it)
		select type (it)
		type is (list_any_iterator)
			it%list => this
			it%index = 0
			nullify(it%current)
		end select
	end function

	logical function list_any_iterator_move_next(this)
		class(list_any_iterator), target, intent(inout) :: this

		list_any_iterator_move_next = .false.

		nullify(this%current)

		if (.not. associated(this%list)) return

		this%index = this%index + 1

		if (this%index > this%list%used) return

		this%current => this%list%items(this%index)%value

		list_any_iterator_move_next = .true.
	end function

	subroutine list_any_iterator_reset(this)
		class(list_any_iterator), intent(inout) :: this

		this%index = 0
		nullify(this%current)
	end subroutine

	subroutine list_any_iterator_assign(lhs,rhs)
		class(list_any_iterator), intent(out) :: lhs
		type(list_any_iterator), intent(in) :: rhs

		lhs%list => rhs%list
		lhs%index = rhs%index
		lhs%current => rhs%current
	end subroutine

	subroutine list_any_iterator_finalize(this)
		type(list_any_iterator), intent(inout) :: this

		nullify(this%current)
		nullify(this%list)
	end subroutine

	subroutine list_any_finalize(this)
		type(list_any), intent(inout) :: this

		if (allocated(this%items)) deallocate(this%items)

		this%used = 0
	end subroutine

end module

module collections_list
    use collections_list_int8
    use collections_list_int16
    use collections_list_int32
    use collections_list_int64
    use collections_list_real32
    use collections_list_real64
#ifdef _R16
    use collections_list_real128
#endif
    use collections_list_complex32
    use collections_list_complex64
#ifdef _R16
    use collections_list_complex128
#endif
    use collections_list_logical
    use collections_list_string
    use collections_list_object
    use collections_list_equatable
    use collections_list_any
end module

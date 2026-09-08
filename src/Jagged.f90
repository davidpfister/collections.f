
 















 
















 















 















 




























































 










module fx_collections_jagged_int8
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_int8
		integer(i1), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_int8_size
    end interface
    
    interface add
        module procedure :: jagged_int8_add

        module procedure :: jagged_int8_add_range

    end interface
    
    interface clear
        module procedure :: jagged_int8_clear
    end interface
contains

	pure integer function jagged_int8_size(this) result(res)
		type(jagged_int8), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_int8_add(this, values)
		type(jagged_int8), allocatable, intent(inout) :: this(:)
		integer(i1), intent(in) :: values(:)

		type(jagged_int8), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_int8_add_range(this, values)
		type(jagged_int8), allocatable, intent(inout) :: this(:)
		type(jagged_int8), intent(in) :: values(:)

		type(jagged_int8), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_int8_clear(this)
		type(jagged_int8), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 





























































































































 















 
















 















 















 




























































 










module fx_collections_jagged_int16
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_int16
		integer(i2), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_int16_size
    end interface
    
    interface add
        module procedure :: jagged_int16_add

        module procedure :: jagged_int16_add_range

    end interface
    
    interface clear
        module procedure :: jagged_int16_clear
    end interface
contains

	pure integer function jagged_int16_size(this) result(res)
		type(jagged_int16), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_int16_add(this, values)
		type(jagged_int16), allocatable, intent(inout) :: this(:)
		integer(i2), intent(in) :: values(:)

		type(jagged_int16), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_int16_add_range(this, values)
		type(jagged_int16), allocatable, intent(inout) :: this(:)
		type(jagged_int16), intent(in) :: values(:)

		type(jagged_int16), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_int16_clear(this)
		type(jagged_int16), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 





























































































































 















 
















 















 















 




























































 










module fx_collections_jagged_int32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_int32
		integer(i4), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_int32_size
    end interface
    
    interface add
        module procedure :: jagged_int32_add

        module procedure :: jagged_int32_add_range

    end interface
    
    interface clear
        module procedure :: jagged_int32_clear
    end interface
contains

	pure integer function jagged_int32_size(this) result(res)
		type(jagged_int32), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_int32_add(this, values)
		type(jagged_int32), allocatable, intent(inout) :: this(:)
		integer(i4), intent(in) :: values(:)

		type(jagged_int32), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_int32_add_range(this, values)
		type(jagged_int32), allocatable, intent(inout) :: this(:)
		type(jagged_int32), intent(in) :: values(:)

		type(jagged_int32), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_int32_clear(this)
		type(jagged_int32), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 





























































































































 















 
















 















 















 




























































 










module fx_collections_jagged_int64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_int64
		integer(i8), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_int64_size
    end interface
    
    interface add
        module procedure :: jagged_int64_add

        module procedure :: jagged_int64_add_range

    end interface
    
    interface clear
        module procedure :: jagged_int64_clear
    end interface
contains

	pure integer function jagged_int64_size(this) result(res)
		type(jagged_int64), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_int64_add(this, values)
		type(jagged_int64), allocatable, intent(inout) :: this(:)
		integer(i8), intent(in) :: values(:)

		type(jagged_int64), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_int64_add_range(this, values)
		type(jagged_int64), allocatable, intent(inout) :: this(:)
		type(jagged_int64), intent(in) :: values(:)

		type(jagged_int64), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_int64_clear(this)
		type(jagged_int64), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 





























































































































 















 
















 















 















 




























































 










module fx_collections_jagged_real32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_real32
		real(r4), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_real32_size
    end interface
    
    interface add
        module procedure :: jagged_real32_add

        module procedure :: jagged_real32_add_range

    end interface
    
    interface clear
        module procedure :: jagged_real32_clear
    end interface
contains

	pure integer function jagged_real32_size(this) result(res)
		type(jagged_real32), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_real32_add(this, values)
		type(jagged_real32), allocatable, intent(inout) :: this(:)
		real(r4), intent(in) :: values(:)

		type(jagged_real32), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_real32_add_range(this, values)
		type(jagged_real32), allocatable, intent(inout) :: this(:)
		type(jagged_real32), intent(in) :: values(:)

		type(jagged_real32), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_real32_clear(this)
		type(jagged_real32), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 





























































































































 















 
















 















 















 




























































 










module fx_collections_jagged_real64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_real64
		real(r8), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_real64_size
    end interface
    
    interface add
        module procedure :: jagged_real64_add

        module procedure :: jagged_real64_add_range

    end interface
    
    interface clear
        module procedure :: jagged_real64_clear
    end interface
contains

	pure integer function jagged_real64_size(this) result(res)
		type(jagged_real64), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_real64_add(this, values)
		type(jagged_real64), allocatable, intent(inout) :: this(:)
		real(r8), intent(in) :: values(:)

		type(jagged_real64), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_real64_add_range(this, values)
		type(jagged_real64), allocatable, intent(inout) :: this(:)
		type(jagged_real64), intent(in) :: values(:)

		type(jagged_real64), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_real64_clear(this)
		type(jagged_real64), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 































































































































 















 
















 















 















 




























































 










module fx_collections_jagged_complex32
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_complex32
		complex(r4), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_complex32_size
    end interface
    
    interface add
        module procedure :: jagged_complex32_add

        module procedure :: jagged_complex32_add_range

    end interface
    
    interface clear
        module procedure :: jagged_complex32_clear
    end interface
contains

	pure integer function jagged_complex32_size(this) result(res)
		type(jagged_complex32), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_complex32_add(this, values)
		type(jagged_complex32), allocatable, intent(inout) :: this(:)
		complex(r4), intent(in) :: values(:)

		type(jagged_complex32), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_complex32_add_range(this, values)
		type(jagged_complex32), allocatable, intent(inout) :: this(:)
		type(jagged_complex32), intent(in) :: values(:)

		type(jagged_complex32), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_complex32_clear(this)
		type(jagged_complex32), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 





























































































































 















 
















 















 















 




























































 










module fx_collections_jagged_complex64
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_complex64
		complex(r8), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_complex64_size
    end interface
    
    interface add
        module procedure :: jagged_complex64_add

        module procedure :: jagged_complex64_add_range

    end interface
    
    interface clear
        module procedure :: jagged_complex64_clear
    end interface
contains

	pure integer function jagged_complex64_size(this) result(res)
		type(jagged_complex64), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_complex64_add(this, values)
		type(jagged_complex64), allocatable, intent(inout) :: this(:)
		complex(r8), intent(in) :: values(:)

		type(jagged_complex64), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_complex64_add_range(this, values)
		type(jagged_complex64), allocatable, intent(inout) :: this(:)
		type(jagged_complex64), intent(in) :: values(:)

		type(jagged_complex64), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_complex64_clear(this)
		type(jagged_complex64), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 































































































































 















 
















 















 















 




























































 










module fx_collections_jagged_logical
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_logical
		logical, allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_logical_size
    end interface
    
    interface add
        module procedure :: jagged_logical_add

        module procedure :: jagged_logical_add_range

    end interface
    
    interface clear
        module procedure :: jagged_logical_clear
    end interface
contains

	pure integer function jagged_logical_size(this) result(res)
		type(jagged_logical), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_logical_add(this, values)
		type(jagged_logical), allocatable, intent(inout) :: this(:)
		logical, intent(in) :: values(:)

		type(jagged_logical), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_logical_add_range(this, values)
		type(jagged_logical), allocatable, intent(inout) :: this(:)
		type(jagged_logical), intent(in) :: values(:)

		type(jagged_logical), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_logical_clear(this)
		type(jagged_logical), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 





























































































































 















 
















 















 















 




























































 










module fx_collections_jagged_string
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_string
		character(:), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_string_size
    end interface
    
    interface add
        module procedure :: jagged_string_add

        module procedure :: jagged_string_add_range

    end interface
    
    interface clear
        module procedure :: jagged_string_clear
    end interface
contains

	pure integer function jagged_string_size(this) result(res)
		type(jagged_string), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_string_add(this, values)
		type(jagged_string), allocatable, intent(inout) :: this(:)
		character(*), intent(in) :: values(:)

		type(jagged_string), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_string_add_range(this, values)
		type(jagged_string), allocatable, intent(inout) :: this(:)
		type(jagged_string), intent(in) :: values(:)

		type(jagged_string), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_string_clear(this)
		type(jagged_string), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 





























































































































 















 
















 















 















 




























































 










module fx_collections_jagged_equatable
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_equatable
		class(equatable), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_equatable_size
    end interface
    
    interface add
        module procedure :: jagged_equatable_add

        module procedure :: jagged_equatable_add_range

    end interface
    
    interface clear
        module procedure :: jagged_equatable_clear
    end interface
contains

	pure integer function jagged_equatable_size(this) result(res)
		type(jagged_equatable), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_equatable_add(this, values)
		type(jagged_equatable), allocatable, intent(inout) :: this(:)
		class(equatable), intent(in) :: values(:)

		type(jagged_equatable), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_equatable_add_range(this, values)
		type(jagged_equatable), allocatable, intent(inout) :: this(:)
		type(jagged_equatable), intent(in) :: values(:)

		type(jagged_equatable), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_equatable_clear(this)
		type(jagged_equatable), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 





























































































































 















 
















 















 















 




























































 










module fx_collections_jagged_object
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_object
		class(object), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_object_size
    end interface
    
    interface add
        module procedure :: jagged_object_add

        module procedure :: jagged_object_add_range

    end interface
    
    interface clear
        module procedure :: jagged_object_clear
    end interface
contains

	pure integer function jagged_object_size(this) result(res)
		type(jagged_object), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_object_add(this, values)
		type(jagged_object), allocatable, intent(inout) :: this(:)
		class(object), intent(in) :: values(:)

		type(jagged_object), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_object_add_range(this, values)
		type(jagged_object), allocatable, intent(inout) :: this(:)
		type(jagged_object), intent(in) :: values(:)

		type(jagged_object), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_object_clear(this)
		type(jagged_object), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 





























































































































 















 
















 















 















 




























































 










module fx_collections_jagged_any
	use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
	use collections_object, only : object
	use collections_equatable, only : equatable

	implicit none; private
	
	public :: size, &
              add, &
              clear

	type, public :: jagged_any
		class(*), allocatable :: values(:)
	end type

	interface size
        module procedure :: jagged_any_size
    end interface
    
    interface add
        module procedure :: jagged_any_add

    end interface
    
    interface clear
        module procedure :: jagged_any_clear
    end interface
contains

	pure integer function jagged_any_size(this) result(res)
		type(jagged_any), intent(in) :: this

		if (allocated(this%values)) then
			res = size(this%values)
		else
			res = 0
		end if
	end function

	subroutine jagged_any_add(this, values)
		type(jagged_any), allocatable, intent(inout) :: this(:)
		class(*), intent(in) :: values(:)

		type(jagged_any), allocatable :: tmp(:)
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		n = size(this)

		allocate(tmp(n + 1))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		allocate(tmp(n + 1)%values, source=values)

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_any_add_range(this, values)
		type(jagged_any), allocatable, intent(inout) :: this(:)
		type(jagged_any), intent(in) :: values(:)

		type(jagged_any), allocatable :: tmp(:)
		integer :: m
		integer :: n

		if (.not. allocated(this)) then
			allocate(this(0))
		end if

		m = size(values)
		n = size(this)

		allocate(tmp(n + m))

		if (n > 0) then
			tmp(:n) = this(:)
		end if

		if (m > 0) then
			tmp(n + 1:n + m) = values(:)
		end if

		call move_alloc(tmp, this)
	end subroutine

	subroutine jagged_any_clear(this)
		type(jagged_any), intent(inout) :: this(:)

		integer :: i

		do i = 1, size(this)
			if (allocated(this(i)%values)) then
				deallocate(this(i)%values)
			end if
		end do
	end subroutine
end module

 




























































































































module fx_collections_jagged
    use fx_collections_jagged_int8
    use fx_collections_jagged_int16
    use fx_collections_jagged_int32
    use fx_collections_jagged_int64
    use fx_collections_jagged_real32
    use fx_collections_jagged_real64

    use fx_collections_jagged_complex32
    use fx_collections_jagged_complex64

    use fx_collections_jagged_logical
    use fx_collections_jagged_string
    use fx_collections_jagged_object
    use fx_collections_jagged_equatable
    use fx_collections_jagged_any
end module

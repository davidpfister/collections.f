!> @file
!! @defgroup group_iterable Iterable sequences
!! Provides the abstract iterable sequence abstraction and its terminal operations.
!!
!! The module defines the common contract implemented by concrete collections and query sequences.
!! Iterables expose iterator-based traversal together with sequence-wide terminal operations for
!! cardinality, membership, quantification, element selection, aggregation, equality, formatting,
!! hashing, and reduction. Terminal operations obtain their own iterator and do not consume or
!! modify the iterable's stored sequence state.
!!
!! Features:
!! - abstract iterator-based traversal;
!! - sequence equality, string conversion, and hashing;
!! - cardinality and membership tests;
!! - predicate-based quantifiers and element selection;
!! - numeric aggregation and ordered minimum/maximum;
!! - reducer-based left-to-right folding.
!!
!! @section module_examples Examples
!! @code{.f90}
!! type(list_int32) :: values
!! integer(i4) :: total
!! real(r8) :: mean
!! values = list_int32([1_i4, 2_i4, 3_i4])
!! total = 0_i4
!! call values%sum(total)
!! call values%average(mean)
!! if (values%any(is_even)) then
!!     ! At least one element is even.
!! end if
!! @endcode
!!
!! Element-selection operations return allocated polymorphic values, while the `_or_default`
!! variants return an unallocated value when no element satisfies the requested cardinality.
module collections_iterable
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_iterator, only : iterator
    use collections_equatable, only: equatable, operator(.equals.)
    use collections_object, only : object, fnv1a, to_bytes, tostring, hash
    use collections_common, only: predicate, function_predicate, reducer, function_reducer
    
    implicit none; private
    
    integer(i8), parameter :: FNV_OFFSET = int(z'CBF29CE484222325', i8)
    integer(i8), parameter :: FNV_PRIME  = int(z'100000001B3', i8)
    
    public :: predicate, reducer

    !> Abstract sequence contract implemented by concrete collections and queries.
    !! Concrete types implement `get_iterator`; all terminal operations build on that contract.
    !! @ingroup group_iterable
    type, abstract, extends(object), public :: iterable
    contains
        procedure(get_iterator_x), deferred, public :: get_iterator
        procedure, pass(lhs), public                :: equals               => iterable_equals
        procedure, pass(this), public               :: to_string            => iterable_to_string
        procedure, pass(this), public               :: get_hash             => iterable_get_hash
        procedure, pass(this), public               :: count                => iterable_count
        procedure, pass(this), public               :: is_empty             => iterable_is_empty
        procedure, pass(this), public               :: includes             => iterable_includes
        procedure, pass(this), private              :: iterable_any_no_predicate
        procedure, pass(this), private              :: iterable_any_predicate
        procedure, pass(this), private              :: iterable_any_function_predicate
        generic, public :: any => iterable_any_no_predicate, iterable_any_predicate, iterable_any_function_predicate
        procedure, pass(this), private              :: iterable_all_predicate
        procedure, pass(this), private              :: iterable_all_function_predicate
        generic, public :: all => iterable_all_predicate, iterable_all_function_predicate
        procedure, pass(this), private              :: iterable_none_predicate
        procedure, pass(this), private              :: iterable_none_function_predicate
        generic, public :: none => iterable_none_predicate, iterable_none_function_predicate
        procedure, pass(this), public               :: first                => iterable_first
        procedure, pass(this), public               :: last                 => iterable_last
        procedure, pass(this), private              :: iterable_single
        procedure, pass(this), private              :: iterable_single_predicate
        procedure, pass(this), private              :: iterable_single_function_predicate
        generic, public :: single => iterable_single, iterable_single_predicate, iterable_single_function_predicate
        procedure, pass(this), public               :: first_or_default     => iterable_first_or_default
        procedure, pass(this), public               :: last_or_default      => iterable_last_or_default
        procedure, pass(this), private              :: iterable_single_or_default
        procedure, pass(this), private              :: iterable_single_or_default_predicate
        procedure, pass(this), private              :: iterable_single_or_default_function_predicate
        generic, public :: single_or_default => iterable_single_or_default, iterable_single_or_default_predicate, iterable_single_or_default_function_predicate
        procedure, pass(this), public               :: sum                  => iterable_sum
        procedure, pass(this), public               :: product              => iterable_product
        procedure, pass(this), public               :: min                  => iterable_min
        procedure, pass(this), public               :: max                  => iterable_max
        procedure, pass(this), public               :: average              => iterable_average
        procedure, pass(this), private              :: iterable_reduce_reducer
        procedure, pass(this), private              :: iterable_reduce_function_reducer
        generic, public :: reduce => iterable_reduce_reducer, iterable_reduce_function_reducer
    end type

    abstract interface
        function get_iterator_x(this) result(it)
            import
            implicit none
            class(iterable), target, intent(in) :: this
            class(iterator), allocatable :: it
        end function
    end interface
    
contains

    logical function iterable_equals(lhs, rhs) result(res)
        class(iterable), intent(in)     :: lhs
        class(equatable), intent(in)    :: rhs
        !private
        integer :: i 
        class(iterator), allocatable :: it1, it2
        
        select type (rhs)
        class is (iterable)
            res = .true.
            it1 = lhs%get_iterator()
            it2 = rhs%get_iterator()
            do while (it1%move_next())
                if (it2%move_next()) then
                    res = it1%current .equals. it2%current
                    if (.not. res) exit
                else
                    res = .false.
                    exit
                end if
            end do
            if (res .and. it2%move_next()) then
                res = .false.
            end if
        class default
            res = .false.
        end select
    end function
    
    function iterable_to_string(this) result(str)
        class(iterable), intent(in)     :: this
        character(:), allocatable :: str
        !private
        class(iterator), allocatable :: it
        integer :: i
        
        str = '('
        it = this%get_iterator()
        i = 0
        do while (it%move_next())
            i = i +1
            if (i > 1) str = str // ', '
            str = str // tostring(it%current)
        end do
        
        str = str // ')'
    end function
    
    function iterable_get_hash(this) result(res)
        class(iterable), intent(in) :: this
        integer(i8) :: res
        !private
        class(iterator), allocatable :: it

        res = FNV_OFFSET
        it = this%get_iterator()
        do while (it%move_next())
            res = ieor(res, hash(it%current))
            res = res * FNV_PRIME
        end do
    end function
    
    integer function iterable_count(this) result(res)
        class(iterable), intent(in) :: this
        !private
        class(iterator), allocatable :: it
        
        res = 0
        it = this%get_iterator()
        do while (it%move_next())
            res = res + 1
        end do
    end function
    
    logical function iterable_is_empty(this) result(res)
        class(iterable), intent(in) :: this
        !private
        class(iterator), allocatable :: it
        
        res = .false.
        it = this%get_iterator()
        res = .not. it%move_next()
    end function
    
    logical function iterable_includes(this, value) result(res)
        class(iterable), intent(in) :: this
        class(*), intent(in)        :: value
        !private
        class(iterator), allocatable :: it
        
        res = .false.
        it = this%get_iterator()
        do while (it%move_next())
            res = it%current .equals. value
            if (res) return
        end do
    end function
    
    logical function iterable_any_no_predicate(this) result(res)
        class(iterable), intent(in) :: this
        !private
        class(iterator), allocatable :: it
        
        it = this%get_iterator()
        res = it%move_next()
    end function
    
    logical function iterable_any_predicate(this, p) result(res)
        class(iterable), intent(in) :: this
        type(predicate), intent(in) :: p
        !private
        class(iterator), allocatable :: it
        
        if (.not. p%associated()) then
            error stop 'iterable%any: predicate is not associated'
        end if

        res = .false.
        it = this%get_iterator()

        do while (it%move_next())
            if (p%apply(it%current)) then
                res = .true.
                return
            end if
        end do
    end function
    
    logical function iterable_any_function_predicate(this, f) result(res)
        class(iterable), intent(in)     :: this
        procedure(function_predicate)   :: f
        !private
        class(iterator), allocatable :: it

        res = .false.
        it = this%get_iterator()

        do while (it%move_next())
            if (f(it%current)) then
                res = .true.
                return
            end if
        end do
    end function
    
    logical function iterable_all_predicate(this, p) result(res)
        class(iterable), intent(in) :: this
        type(predicate), intent(in) :: p
        !private
        class(iterator), allocatable :: it

        if (.not. associated(p%apply)) then
            error stop 'iterable%all: predicate is not associated'
        end if

        res = .true.
        it = this%get_iterator()

        do while (it%move_next())
            if (.not. p%apply(it%current)) then
                res = .false.
                return
            end if
        end do
    end function
    
    logical function iterable_all_function_predicate(this, f) result(res)
        class(iterable), intent(in)     :: this
        procedure(function_predicate)   :: f
        !private
        class(iterator), allocatable :: it

        res = .true.
        it = this%get_iterator()

        do while (it%move_next())
            if (.not. f(it%current)) then
                res = .false.
                return
            end if
        end do
    end function
    
    logical function iterable_none_predicate(this, p) result(res)
        class(iterable), intent(in) :: this
        type(predicate), intent(in) :: p
        !private
        class(iterator), allocatable :: it

        if (.not. associated(p%apply)) then
            error stop 'iterable%none: predicate is not associated'
        end if

        res = .true.
        it = this%get_iterator()

        do while (it%move_next())
            if (p%apply(it%current)) then
                res = .false.
                return
            end if
        end do
    end function
    
    logical function iterable_none_function_predicate(this, f) result(res)
        class(iterable), intent(in)     :: this
        procedure(function_predicate)   :: f
        !private
        class(iterator), allocatable :: it

        res = .true.
        it = this%get_iterator()

        do while (it%move_next())
            if (f(it%current)) then
                res = .false.
                return
            end if
        end do
    end function

    function iterable_first(this) result(value)
        class(iterable), intent(in) :: this
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        if (.not. it%move_next()) then
            error stop 'iterable%first: sequence contains no elements'
        end if

        allocate(value, source=it%current)
    end function
    
    function iterable_last(this) result(value)
        class(iterable), intent(in) :: this
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it
        integer :: count, i
        logical :: next
        
        it = this%get_iterator()
        count = this%count()

        if (count == 0) then
            error stop 'iterable%last: sequence contains no elements'
        end if

        i = 0
        do while (i < count)
            next = it%move_next()
            i = i + 1
        end do
        allocate(value, source=it%current)
    end function
    
    function iterable_single(this) result(value)
        class(iterable), intent(in) :: this
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        if (.not. it%move_next()) then
            error stop 'iterable%single: sequence contains no elements'
        end if

        allocate(value, source=it%current)
        if (it%move_next()) then
            error stop 'iterable%single: sequence contains more than one element'
        end if
    end function
    
    function iterable_single_predicate(this, p) result(value)
        class(iterable), intent(in) :: this
        type(predicate), intent(in) :: p
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        if (.not. associated(p%apply)) then
            error stop 'iterable%none: predicate is not associated'
        end if

        it = this%get_iterator()
        do while (it%move_next())
            if (p%apply(it%current)) then
                if (allocated(value)) then
                    error stop 'iterable%single: sequence contains more than one element'
                end if
                allocate(value, source=it%current)
            end if
        end do
    end function
    
    function iterable_single_function_predicate(this, f) result(value)
        class(iterable), intent(in)     :: this
        procedure(function_predicate)   :: f
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        do while (it%move_next())
            if (f(it%current)) then
                if (allocated(value)) then
                    error stop 'iterable%single: sequence contains more than one element'
                end if
                allocate(value, source=it%current)
            end if
        end do
    end function
    
    function iterable_first_or_default(this) result(value)
        class(iterable), intent(in) :: this
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        if (it%move_next()) then
            allocate(value, source=it%current)
        end if
    end function
    
    function iterable_last_or_default(this) result(value)
        class(iterable), intent(in) :: this
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it
        integer :: count, i
        logical :: next
        
        it = this%get_iterator()
        count = this%count()
        if (count == 0) return
        
        i = 0
        do while (i < count)
            next = it%move_next()
            i = i + 1
        end do
        allocate(value, source=it%current)
    end function
    
    function iterable_single_or_default(this) result(value)
        class(iterable), intent(in) :: this
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        if (.not. it%move_next()) return

        allocate(value, source=it%current)
        if (it%move_next()) then
            error stop 'iterable%single_or_default: sequence contains more than one element'
        end if
    end function
    
    function iterable_single_or_default_predicate(this, p) result(value)
        class(iterable), intent(in) :: this
        type(predicate), intent(in) :: p
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        it = this%get_iterator()
        do while (it%move_next())
            if (p%apply(it%current)) then
                if (allocated(value)) then
                    error stop 'iterable%single_or_default: sequence contains more than one element'
                end if
                allocate(value, source=it%current)
            end if
        end do
    end function
    
    function iterable_single_or_default_function_predicate(this, f) result(value)
        class(iterable), intent(in)     :: this
        procedure(function_predicate)   :: f
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        do while (it%move_next())
            if (f(it%current)) then
                if (allocated(value)) then
                    error stop 'iterable%single_or_default: sequence contains more than one element'
                end if
                allocate(value, source=it%current)
            end if
        end do
    end function
    
    subroutine iterable_sum(this, res)
        class(iterable), intent(in) :: this
        class(*), intent(inout)     :: res
        !private
        class(iterator), allocatable :: it
        class(*), allocatable :: current
        integer :: count
        
        it = this%get_iterator()

        count = 0
        do while (it%move_next())
            count = count + 1
            select type (res)
            type is (integer(i1))
                select type (v => it%current)
                type is (integer(i1))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (integer(i2))
                select type (v => it%current)
                type is (integer(i2))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (integer(i4))
                select type (v => it%current)
                type is (integer(i4))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (integer(i8))
                select type (v => it%current)
                type is (integer(i8))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (real(r4))
                select type (v => it%current)
                type is (real(r4))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (real(r8))
                select type (v => it%current)
                type is (real(r8))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (real(r16))
                select type (v => it%current)
                type is (real(r16))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (complex(r4))
                select type (v => it%current)
                type is (complex(r4))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (complex(r8))
                select type (v => it%current)
                type is (complex(r8))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
#ifdef _R16
            type is (complex(r16))
                select type (v => it%current)
                type is (complex(r16))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
#endif
            class default
                error stop 'iterable%sum: unsupported element type'
            end select
        end do
    end subroutine
    
    subroutine iterable_product(this, res)
        class(iterable), intent(in) :: this
        class(*), intent(inout)     :: res
        !private
        class(iterator), allocatable :: it
        class(*), allocatable :: current
        integer :: count
        
        it = this%get_iterator()

        count = 0
        do while (it%move_next())
            count = count + 1
            select type (res)
            type is (integer(i1))
                select type (v => it%current)
                type is (integer(i1))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (integer(i2))
                select type (v => it%current)
                type is (integer(i2))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (integer(i4))
                select type (v => it%current)
                type is (integer(i4))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (integer(i8))
                select type (v => it%current)
                type is (integer(i8))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (real(r4))
                select type (v => it%current)
                type is (real(r4))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (real(r8))
                select type (v => it%current)
                type is (real(r8))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (real(r16))
                select type (v => it%current)
                type is (real(r16))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (complex(r4))
                select type (v => it%current)
                type is (complex(r4))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (complex(r8))
                select type (v => it%current)
                type is (complex(r8))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
#ifdef _R16
            type is (complex(r16))
                select type (v => it%current)
                type is (complex(r16))
                    if (count == 1) then 
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
#endif
            class default
                error stop 'iterable%sum: unsupported element type'
            end select
        end do
    end subroutine
    
    subroutine iterable_min(this, value)
        class(iterable), intent(in) :: this
        class(*), intent(inout)     :: value
        !private
        class(iterator), allocatable :: it
        integer :: count
        
        it = this%get_iterator()

        count = 0
        do while (it%move_next())
            count = count + 1
            select type (value)
            type is (integer(i1))
                select type (v => it%current)
                type is (integer(i1))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i2))
                select type (v => it%current)
                type is (integer(i2))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i4))
                select type (v => it%current)
                type is (integer(i4))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i8))
                select type (v => it%current)
                type is (integer(i8))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r4))
                select type (v => it%current)
                type is (real(r4))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r8))
                select type (v => it%current)
                type is (real(r8))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r16))
                select type (v => it%current)
                type is (real(r16))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (character(*))
                select type (v => it%current)
                type is (character(*))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            class default
                error stop 'iterable%min: element type is not ordered'
            end select
        end do
    end subroutine
    
    subroutine iterable_max(this, value)
        class(iterable), intent(in) :: this
        class(*), intent(inout)     :: value
        !private
        class(iterator), allocatable :: it
        integer :: count
        
        it = this%get_iterator()

        count = 0
        do while (it%move_next())
            count = count + 1
            select type (value)
            type is (integer(i1))
                select type (v => it%current)
                type is (integer(i1))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i2))
                select type (v => it%current)
                type is (integer(i2))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i4))
                select type (v => it%current)
                type is (integer(i4))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i8))
                select type (v => it%current)
                type is (integer(i8))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r4))
                select type (v => it%current)
                type is (real(r4))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r8))
                select type (v => it%current)
                type is (real(r8))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r16))
                select type (v => it%current)
                type is (real(r16))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (character(*))
                select type (v => it%current)
                type is (character(*))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            class default
                error stop 'iterable%min: element type is not ordered'
            end select
        end do
    end subroutine
    
    subroutine iterable_average(this, value)
        class(iterable), intent(in) :: this
        real(r8), intent(inout)     :: value
        !private
        class(iterator), allocatable :: it
        integer :: n
        real(r8) :: total
        
        it = this%get_iterator()
        if (.not. it%move_next()) then
            error stop 'iterable%average: sequence contains no elements'
        end if

        select type (x => it%current)
        type is (integer(i1))
            total = real(x, r8)
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (integer(i1))
                    total = total + real(x, r8)
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        type is (integer(i2))
            total = real(x, r8)
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (integer(i2))
                    total = total + real(x, r8)
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        type is (integer(i4))
            total = real(x, r8)
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (integer(i4))
                    total = total + real(x, r8)
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        type is (integer(i8))
            total = real(x, r8)
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (integer(i8))
                    total = total + real(x, r8)
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        type is (real(r4))
            total = x
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (real(r4))
                    total = total + x
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value =total / real(n, r8)
        type is (real(r8))
            total = x
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (real(r8))
                    total = total + x
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        type is (real(r16))
            total = x
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (real(r16))
                    total = total + x
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        class default
            error stop 'iterable%average: unsupported element type'
        end select
    end subroutine
    
    subroutine iterable_reduce_reducer(this, r, value)
        class(iterable), intent(in)         :: this
        type(reducer), intent(in)           :: r
        class(*), allocatable, intent(out)  :: value
        !private
        class(iterator), allocatable :: it
        class(*), allocatable :: next

        if (.not. r%associated()) then
            error stop 'iterable%reduce: reducer is not associated'
        end if

        it = this%get_iterator()

        if (.not. it%move_next()) then
            error stop 'iterable%reduce: sequence contains no elements'
        end if

        allocate(value, source=it%current)
        do while (it%move_next())
            next = r%apply(value, it%current)
            call move_alloc(next, value)
        end do
    end subroutine
    
    subroutine iterable_reduce_function_reducer(this, f, value)
        class(iterable), intent(in)         :: this
        procedure(function_reducer)         :: f
        class(*), allocatable, intent(out)  :: value
        !private
        class(iterator), allocatable :: it
        class(*), allocatable :: next

        it = this%get_iterator()

        if (.not. it%move_next()) then
            error stop 'iterable%reduce: sequence contains no elements'
        end if

        allocate(value, source=it%current)
        do while (it%move_next())
            next = f(value, it%current)
            call move_alloc(next, value)
        end do
    end subroutine
end module
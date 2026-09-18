module collections_tuple
    use, intrinsic :: iso_fortran_env, only : i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_object, only : object, fnv1a, to_bytes, operator(.tostring.), operator(.hash.)
    use collections_equatable, only: equatable, operator(.equals.)
    use collections_query_array, only: array

    implicit none; private
    
    public :: size

    integer(i8), parameter :: FNV_OFFSET = int(z'CBF29CE484222325', i8)
    integer(i8), parameter :: FNV_PRIME  = int(z'100000001B3', i8)

    type, extends(object), public :: tuple
    private
        class(*), allocatable   :: item1
        class(*), allocatable   :: item2
        class(*), allocatable   :: item3
        class(*), allocatable   :: item4
        class(*), allocatable   :: item5
        class(*), allocatable   :: item6
        class(*), allocatable   :: item7
        class(*), allocatable   :: item8
        integer                 :: count = 0
    contains
        procedure, pass(this), public :: get => tuple_get
        procedure, pass(this), public :: at => tuple_at
        procedure, pass(this), public :: size => tuple_size
        procedure, pass(this), public :: to_string => tuple_to_string
        procedure, pass(this), public :: get_hash => tuple_get_hash
        procedure, pass(lhs), public  :: equals => tuple_equals
        final :: tuple_finalize
    end type

    interface tuple
        module procedure :: tuple_2
        module procedure :: tuple_3
        module procedure :: tuple_4
        module procedure :: tuple_5
        module procedure :: tuple_6
        module procedure :: tuple_7
        module procedure :: tuple_8
    end interface
    
    interface size
        module procedure :: tuple_size
    end interface

contains

    function tuple_2(a, b) result(this)
        class(*), intent(in) :: a(..), b(..)
        type(tuple) :: this

        select rank(a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select
        
        select rank(b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        this%count = 2
    end function

    function tuple_3(a, b, c) result(this)
        class(*), intent(in) :: a(..), b(..), c(..)
        type(tuple) :: this

        select rank(a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select
        
        select rank(b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank(c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        this%count = 3
    end function

    function tuple_4(a, b, c, d) result(this)
        class(*), intent(in) :: a(..), b(..), c(..), d(..)
        type(tuple) :: this

        select rank(a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select
        
        select rank(b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank(c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        select rank(d)
        rank(0); allocate(this%item4, source=d)
        rank(1); allocate(this%item4, source=array(d))
        end select

        this%count = 4
    end function


    function tuple_5(a, b, c, d, e) result(this)
        class(*), intent(in) :: a(..), b(..), c(..), d(..), e(..)
        type(tuple) :: this

        select rank(a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select
        
        select rank(b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank(c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        select rank(d)
        rank(0); allocate(this%item4, source=d)
        rank(1); allocate(this%item4, source=array(d))
        end select

        select rank(e)
        rank(0); allocate(this%item5, source=e)
        rank(1); allocate(this%item5, source=array(e))
        end select

        this%count = 5
    end function

    function tuple_6(a, b, c, d, e, f) result(this)
        class(*), intent(in) :: a(..), b(..), c(..), d(..), e(..), f(..)
        type(tuple) :: this

        select rank(a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select
        
        select rank(b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank(c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        select rank(d)
        rank(0); allocate(this%item4, source=d)
        rank(1); allocate(this%item4, source=array(d))
        end select

        select rank(e)
        rank(0); allocate(this%item5, source=e)
        rank(1); allocate(this%item5, source=array(e))
        end select

        select rank(f)
        rank(0); allocate(this%item6, source=f)
        rank(1); allocate(this%item6, source=array(f))
        end select

        this%count = 6
    end function

    function tuple_7(a, b, c, d, e, f, g) result(this)
        class(*), intent(in) :: a(..), b(..), c(..), d(..), e(..), f(..), g(..)
        type(tuple) :: this

        select rank(a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select
        
        select rank(b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank(c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        select rank(d)
        rank(0); allocate(this%item4, source=d)
        rank(1); allocate(this%item4, source=array(d))
        end select

        select rank(e)
        rank(0); allocate(this%item5, source=e)
        rank(1); allocate(this%item5, source=array(e))
        end select

        select rank(f)
        rank(0); allocate(this%item6, source=f)
        rank(1); allocate(this%item6, source=array(f))
        end select

        select rank(g)
        rank(0); allocate(this%item7, source=g)
        rank(1); allocate(this%item7, source=array(g))
        end select

        this%count = 7
    end function

    function tuple_8(a, b, c, d, e, f, g, h) result(this)
        class(*), intent(in) :: a(..), b(..), c(..), d(..), e(..), f(..), g(..), h(..)
        type(tuple) :: this

        select rank(a)
        rank(0); allocate(this%item1, source=a)
        rank(1); allocate(this%item1, source=array(a))
        end select
        
        select rank(b)
        rank(0); allocate(this%item2, source=b)
        rank(1); allocate(this%item2, source=array(b))
        end select

        select rank(c)
        rank(0); allocate(this%item3, source=c)
        rank(1); allocate(this%item3, source=array(c))
        end select

        select rank(d)
        rank(0); allocate(this%item4, source=d)
        rank(1); allocate(this%item4, source=array(d))
        end select

        select rank(e)
        rank(0); allocate(this%item5, source=e)
        rank(1); allocate(this%item5, source=array(e))
        end select

        select rank(f)
        rank(0); allocate(this%item6, source=f)
        rank(1); allocate(this%item6, source=array(f))
        end select

        select rank(g)
        rank(0); allocate(this%item7, source=g)
        rank(1); allocate(this%item7, source=array(g))
        end select

        select rank(h)
        rank(0); allocate(this%item8, source=h)
        rank(1); allocate(this%item8, source=array(h))
        end select

        this%count = 8
    end function

    function tuple_get(this, index) result(value)
        class(tuple), intent(in) :: this
        integer, intent(in) :: index
        class(*), allocatable :: value

        select case (index)
        case (1); allocate(value, source=this%item1)
        case (2); allocate(value, source=this%item2)
        case (3); allocate(value, source=this%item3)
        case (4); allocate(value, source=this%item4)
        case (5); allocate(value, source=this%item5)
        case (6); allocate(value, source=this%item6)
        case (7); allocate(value, source=this%item7)
        case (8); allocate(value, source=this%item8)
        case default
            error stop 'tuple: index out of bounds'
        end select
    end function

    function tuple_at(this, index) result(value)
        class(tuple), target, intent(in)    :: this
        integer, intent(in)                 :: index
        class(*), pointer :: value

        nullify(value)

        select case (index)
        case (1); value => this%item1
        case (2); value => this%item2
        case (3); value => this%item3
        case (4); value => this%item4
        case (5); value => this%item5
        case (6); value => this%item6
        case (7); value => this%item7
        case (8); value => this%item8
        case default
            error stop 'tuple: index out of bounds'
        end select
    end function

    pure integer function tuple_size(this)
        class(tuple), intent(in) :: this

        tuple_size = this%count
    end function

    function tuple_get_hash(this) result(hash)
        class(tuple), intent(in) :: this
        integer(i8) :: hash
        !private
        integer(i8) :: item_hash
        integer :: i

        hash = FNV_OFFSET

        do i = 1, this%count
            select case (i)
            case (1); item_hash = .hash. this%item1
            case (2); item_hash = .hash. this%item2
            case (3); item_hash = .hash. this%item3
            case (4); item_hash = .hash. this%item4
            case (5); item_hash = .hash. this%item5
            case (6); item_hash = .hash. this%item6
            case (7); item_hash = .hash. this%item7
            case (8); item_hash = .hash. this%item8
            case default; error stop 'tuple: index out of bounds'
            end select
            hash = ieor(hash, item_hash)
            hash = hash * FNV_PRIME
        end do
    end function

    function tuple_to_string(this) result(str)
        class(tuple), intent(in) :: this
        character(:), allocatable :: str
        !private
        character(:), allocatable :: item
        integer :: i

        str = '{'

        do i = 1, this%count
            if (i > 1) str = str // ', '

            select case (i)
            case (1); item = .tostring. this%item1
            case (2); item = .tostring. this%item2
            case (3); item = .tostring. this%item3
            case (4); item = .tostring. this%item4
            case (5); item = .tostring. this%item5
            case (6); item = .tostring. this%item6
            case (7); item = .tostring. this%item7
            case (8); item = .tostring. this%item8
            case default; error stop 'tuple: index out of bounds'
            end select
            str = str // item
        end do

        str = str // '}'
    end function
    
    logical function tuple_equals(lhs, rhs) result(res)
        class(tuple), intent(in) :: lhs
        class(equatable), intent(in) :: rhs
        !private
        integer :: i 
        
        select type (rhs)
        type is (tuple)
            res = .true.
            do i = 1, lhs%count
                select case (i)
                case (1); res = lhs%item1 .equals. rhs%item1
                case (2); res = lhs%item2 .equals. rhs%item2
                case (3); res = lhs%item3 .equals. rhs%item3
                case (4); res = lhs%item4 .equals. rhs%item4
                case (5); res = lhs%item5 .equals. rhs%item5
                case (6); res = lhs%item6 .equals. rhs%item6
                case (7); res = lhs%item7 .equals. rhs%item7
                case (8); res = lhs%item8 .equals. rhs%item8
                case default; error stop 'tuple: index out of bounds'
                end select
                if (.not. res) exit
            end do
        class default
            res = .false.
        end select
    end function

    subroutine tuple_finalize(this)
        type(tuple), intent(inout) :: this

        if (allocated(this%item1)) deallocate(this%item1)
        if (allocated(this%item2)) deallocate(this%item2)
        if (allocated(this%item3)) deallocate(this%item3)
        if (allocated(this%item4)) deallocate(this%item4)
        if (allocated(this%item5)) deallocate(this%item5)
        if (allocated(this%item6)) deallocate(this%item6)
        if (allocated(this%item7)) deallocate(this%item7)
        if (allocated(this%item8)) deallocate(this%item8)

        this%count = 0
    end subroutine
end module
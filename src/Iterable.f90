module collections_iterable
    use, intrinsic :: iso_fortran_env, only : i8 => int64
    use collections_iterator, only : iterator
    use collections_equatable, only: equatable, operator(.equals.)
    use collections_object, only : object, fnv1a, to_bytes, operator(.tostring.), operator(.hash.)
    
    implicit none; private
    
    integer(i8), parameter :: FNV_OFFSET = int(z'CBF29CE484222325', i8)
    integer(i8), parameter :: FNV_PRIME  = int(z'100000001B3', i8)

    type, abstract, extends(object), public :: iterable
    contains
        procedure(get_iterator_x), deferred, public :: get_iterator
        procedure, pass(lhs), public                :: equals => iterable_equals
        procedure, pass(this), public               :: to_string => iterable_to_string
        procedure, pass(this), public               :: get_hash => iterable_get_hash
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
            str = str // .tostring. it%current
        end do
        
        str = str // ')'
    end function
    
    function iterable_get_hash(this) result(hash)
        class(iterable), intent(in) :: this
        integer(i8) :: hash
        !private
        class(iterator), allocatable :: it

        hash = FNV_OFFSET
        it = this%get_iterator()
        do while (it%move_next())
            hash = ieor(hash, .hash. it%current)
            hash = hash * FNV_PRIME
        end do
    end function
end module
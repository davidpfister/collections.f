module collections_object
    use, intrinsic :: iso_fortran_env, only : i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => real128
    use collections_equatable, only: equatable, operator(.equals.)

    implicit none; private

    public :: operator(.equals.), operator(.tostring.), operator(.hash.)
    public :: equatable
    public :: to_bytes, &
              fnv1a

    type, abstract, extends(equatable), public :: object
    contains
        procedure(object_to_string_x), deferred, public :: to_string
        procedure(object_hash_x), deferred, public      :: get_hash
        procedure, pass(this), private                  :: object_write_formatted
        generic :: write(formatted)     => object_write_formatted
    end type

    abstract interface
        function object_to_string_x(this) result(res)
            import
            implicit none
            class(object), intent(in) :: this
            character(:), allocatable :: res
        end function

        integer(i8) function object_hash_x(this)
            import
            implicit none
            class(object), intent(in) :: this
        end function
    end interface
    
    interface operator(.tostring.)
        module procedure :: object_to_string
    end interface
    
    interface operator(.hash.)
        module procedure :: object_get_hash
    end interface

contains

    pure function fnv1a(bytes) result(hash)
        integer(i1), intent(in) :: bytes(:)
        integer(i8) :: hash
        !private
        integer :: i
        integer(i8) :: byte

        integer(i8), parameter :: FNV_OFFSET = int(z'CBF29CE484222325',i8)
        integer(i8), parameter :: FNV_PRIME  = int(z'100000001B3',i8)

        hash = FNV_OFFSET
        do i = 1, size(bytes)
            byte = iand(int(bytes(i),i8),int(z'FF',i8))
            hash = ieor(hash,byte)
            hash = hash*FNV_PRIME
        end do
    end function

    pure subroutine to_bytes(value, bytes)
        class(*), intent(in)                    :: value
        integer(i1), allocatable, intent(out)   :: bytes(:)
        !private
        integer :: n

        n = storage_size(value)/8
        allocate(bytes(n))
        bytes = transfer(value,bytes)
    end subroutine

    subroutine object_write_formatted(this, unit, iotype, v_list, iostat, iomsg)
        class(object), intent(in)   :: this
        integer, intent(in)         :: unit
        character(*), intent(in)    :: iotype
        integer, intent(in)         :: v_list(:)
        integer, intent(out)        :: iostat
        character(*), intent(inout) :: iomsg
        !private
        character(:), allocatable :: str

        iostat = 0; iomsg = ''

        str = this%to_string()
        write(unit,'(A)', iostat = iostat, iomsg = iomsg) str
    end subroutine
    
    function object_to_string(value) result(str)
        class(*), intent(in) :: value
        character(:), allocatable :: str

        allocate(character(100)::str)
        select type (value)
        type is (integer(i1));  write(str, '(I4)') value
        type is (integer(i2));  write(str, '(I6)') value
        type is (integer(i4));  write(str, '(I11)') value
        type is (integer(i8));  write(str, '(I20)') value
        type is (real(r4));     write(str, '(E13.6E2)') value
        type is (real(r8));     write(str, '(E23.15E3)') value
        type is (real(r16));    write(str, '(E42.33E4)') value
        type is (complex(r4));  write(str, '(E13.6E2)') value
        type is (complex(r8));  write(str, '(E23.15E3)') value
        type is (complex(r16)); write(str, '(E42.33E4)') value
        type is (logical);      write(str, '(L1)') value
        type is (character(*)); str = value
        class is (object);      str = value%to_string()
        class default;          str = '?'
        end select
        str = trim(adjustl(str))
    end function
    
    function object_get_hash(value) result(hash)
        class(*), intent(in) :: value
        integer(i8) :: hash
        !private
        integer(i1), allocatable :: bytes(:)

        select type (value)
        class is (object)
            hash = value%get_hash()
        class default
            call to_bytes(value, bytes)
            hash = fnv1a(bytes)
        end select
    end function
end module
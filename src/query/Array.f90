module collections_query_array
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_common, only: ssize

    implicit none; private

    public :: array, array_iterable

#ifdef __GFORTRAN__
    type :: string
        character(:), allocatable :: chars
    end type
#endif
    type, extends(iterable) :: array_iterable
    private
        class(*), allocatable :: values(:)
    contains
        procedure, pass(this), public :: get_iterator => array_get_iterator
    end type

    type, extends(iterator) :: array_iterator
    private
        class(array_iterable), pointer :: source => null()
        integer :: index = 0
    contains
        procedure, pass(this), public :: move_next => array_iterator_move_next
        procedure, pass(this), public :: reset => array_iterator_reset
    end type

    interface array
        module procedure :: array_create_from_scalar
        module procedure :: array_create_from_array
    end interface

contains

    function array_create_from_scalar(value) result(res)
        class(*), intent(in) :: value
        class(iterable), allocatable :: res
        !private
        class(*), allocatable :: tmp(:)
        
        allocate(tmp(1), source = value)
        allocate(res, source = array_create_from_array(tmp))
    end function
    
    function array_create_from_array(values) result(res)
        class(*), intent(in) :: values(:)
#ifdef __GFORTRAN__
        class(iterable), allocatable :: res
        !private
        integer :: i
        type(string), allocatable :: str(:)
        
        allocate(array_iterable :: res)
        select type(res)
        type is (array_iterable)
            select type (values)
            type is (character(*))
                allocate(str(size(values)))
                do i = 1, size(values)
                    str(i) = string(values(i))
                end do
                allocate(res%values, source = str)
            class default
                allocate(res%values(size(values)), source=values(:))
            end select
        end select
#else
        type(array_iterable) :: res
        
        allocate(res%values(size(values)), source=values(:))
#endif
    end function

    function array_get_iterator(this) result(it)
        class(array_iterable), target, intent(in) :: this
        class(iterator), allocatable :: it
        !private
        type(array_iterator), allocatable :: tmp

        allocate(array_iterator :: it)
        select type (it)
        type is (array_iterator)
            it%source => this
            it%index = 0
        end select
    end function

    logical function array_iterator_move_next(this)
        class(array_iterator), target, intent(inout) :: this

        array_iterator_move_next = .false.
        nullify(this%current)

        if (.not. associated(this%source)) return
        if (this%index >= ssize(this%source%values)) return
        this%index = this%index + 1
        select type(v => this%source%values(this%index))
#ifdef __GFORTRAN__
        type is (string)
            this%current => v%chars
#endif
        class default
            this%current => v
        end select
        array_iterator_move_next = .true.
    end function

    subroutine array_iterator_reset(this)
        class(array_iterator), intent(inout) :: this

        this%index = 0
        nullify(this%current)
    end subroutine
end module
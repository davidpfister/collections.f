module collections_array
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator

    implicit none; private

    public :: array, array_iterable
    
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
        module procedure array_create
    end interface

contains

    function array_create(values) result(res)
        class(*), intent(in) :: values(:)
        type(array_iterable) :: res
        !private
        integer :: i 
        
        allocate(res%values(size(values)), source=values(:))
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
        if (this%index >= size(this%source%values)) return
        this%index = this%index + 1
        this%current => this%source%values(this%index)
        array_iterator_move_next = .true.
    end function

    subroutine array_iterator_reset(this)
        class(array_iterator), intent(inout) :: this

        this%index = 0
        nullify(this%current)
    end subroutine
end module
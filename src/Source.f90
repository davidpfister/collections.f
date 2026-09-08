module collections_query_source
    use collections_iterable, only : iterable
    use collections_array
    
    implicit none; private

    public :: source_handle

    type :: source_handle
    private
        class(iterable), pointer :: source => null()
        class(iterable), allocatable :: owned_source
    contains
        procedure, pass(this), public   :: borrow => source_borrow
        procedure, pass(this), public   :: own    => source_own
        procedure, pass(this), public   :: get    => source_get
        procedure, pass(this), private  :: clear  => source_clear
        final :: source_finalize
    end type

contains

    subroutine source_borrow(this, source)
        class(source_handle), intent(inout) :: this
        class(iterable), target, intent(in) :: source

        call source_clear(this)

        this%source => source
    end subroutine

    subroutine source_own(this, source)
        class(source_handle), target, intent(inout) :: this
        class(iterable), intent(in) :: source

        call source_clear(this)

        allocate(this%owned_source, source=source)
    end subroutine

    function source_get(this) result(source)
        class(source_handle), target, intent(in) :: this
        class(iterable), pointer :: source

        if (allocated(this%owned_source)) then
            source => this%owned_source
        else
            source => this%source
        end if
    end function

    subroutine source_clear(this)
        class(source_handle), intent(inout) :: this

        nullify(this%source)
        if (allocated(this%owned_source)) deallocate(this%owned_source)
    end subroutine

    subroutine source_finalize(this)
        type(source_handle), intent(inout) :: this

        call this%clear()
    end subroutine
end module
module collections_query_zip
    use collections_iterator, only : iterator
    use collections_iterable, only : iterable
    use collections_query_source, only : source_handle
    use collections_tuple, only : tuple

    implicit none; private

    public :: operator(.zip.), zip, zip_selector

    abstract interface
        function zip_selector_x(first, second) result(value)
            import
            implicit none
            class(*), intent(in) :: first
            class(*), intent(in) :: second
            class(*), allocatable :: value
        end function
    end interface

    type :: zip_selector
    private
        procedure(zip_selector_x), pointer, nopass :: procedure => null()
    end type

    interface zip_selector
        module procedure make_zip_selector
    end interface

    type, extends(iterable), public :: zip_query
    private
        type(source_handle) :: first_source
        type(source_handle) :: second_source
        logical             :: has_selector = .false.
        type(zip_selector)  :: selector
    contains
        procedure, pass(this) :: get_iterator => zip_get_iterator
    end type

    type, extends(iterator), public :: zip_iterator
    private
        class(zip_query), pointer       :: query => null()
        class(iterator), allocatable    :: first_iterator
        class(iterator), allocatable    :: second_iterator
        class(*), allocatable           :: value
    contains
        procedure, pass(this), public :: move_next => zip_move_next
        procedure, pass(this), public :: reset     => zip_reset
        final :: zip_finalize
    end type

    interface operator(.zip.)
        module procedure zip_unary
        module procedure zip_binary
    end interface
    
    interface zip
        module procedure zip_unary
        module procedure zip_binary
    end interface

contains

    function make_zip_selector(procedure) result(selector)
        procedure(zip_selector_x) :: procedure
        type(zip_selector) :: selector

        selector%procedure => procedure
    end function

    function zip_unary(sources) result(query)
        type(tuple), intent(in) :: sources
        type(zip_query) :: query

        if (sources%size() /= 2) then
            error stop 'zip: exactly two sources are required'
        end if
        
        select type (v => sources%at(1))
        class is (iterable)
            call query%first_source%own(v)
        class default
            error stop 'zip: unsupported type'
        end select
        
        select type (v => sources%at(2))
        class is (iterable)
            call query%second_source%own(v)
        class default
            error stop 'zip: unsupported type'
        end select
    end function

    function zip_binary(sources, selector) result(query)
        type(tuple), intent(in) :: sources
        type(zip_selector), intent(in) :: selector
        type(zip_query) :: query

        if (sources%size() /= 2) then
            error stop 'zip: exactly two sources are required'
        end if

        if (.not. associated(selector%procedure)) then
            error stop 'zip: selector is not associated'
        end if

        select type (v => sources%at(1))
        class is (iterable)
            call query%first_source%own(v)
        class default
            error stop 'zip: unsupported type'
        end select
        
        select type (v => sources%at(2))
        class is (iterable)
            call query%second_source%own(v)
        class default
            error stop 'zip: unsupported type'
        end select

        query%selector = selector
        query%has_selector = .true.
    end function

    function zip_get_iterator(this) result(it)
        class(zip_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        !private
        class(iterable), pointer :: source
        
        allocate(zip_iterator :: it)

        select type (it)
        type is (zip_iterator)
            it%query => this
            source => this%first_source%get()
            
            if (associated(source)) then
                it%first_iterator = source%get_iterator()
            end if
            
            source => this%second_source%get()
            
            if (associated(source)) then
                it%second_iterator = source%get_iterator()
            end if  
            nullify(it%current)
        end select
    end function

    logical function zip_move_next(this)
        class(zip_iterator), target, intent(inout) :: this
        !private
        class(*), pointer :: first
        class(*), pointer :: second

        nullify(this%current)

        if (.not. this%first_iterator%move_next()) then
            zip_move_next = .false.
            return
        end if

        if (.not. this%second_iterator%move_next()) then
            zip_move_next = .false.
            return
        end if

        first  => this%first_iterator%current
        second => this%second_iterator%current

        if (this%query%has_selector) then
            this%value = this%query%selector%procedure(first, second)
        else
            this%value = tuple(first, second)
        end if
        this%current => this%value
        zip_move_next = .true.
    end function

    subroutine zip_reset(this)
        class(zip_iterator), intent(inout) :: this

        call this%first_iterator%reset()
        call this%second_iterator%reset()

        if (allocated(this%value)) then
            deallocate(this%value)
        end if

        nullify(this%current)
    end subroutine

    subroutine zip_finalize(this)
        type(zip_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)
    end subroutine

end module
module collections_query_where
    use collections_iterable, only : iterable
    use collections_iterator, only : iterator
    use collections_array, only : array
    use collections_query_source, only : source_handle

    implicit none; private
    
    public :: operator(.where.)

    abstract interface
        logical function where_predicate(value)
            implicit none
            class(*), intent(in) :: value
        end function
    end interface
    
    type, public :: predicate
        procedure(where_predicate), pointer, nopass :: apply => null()
    contains
        final :: predicate_finalize
    end type

    type, extends(iterable) :: where_query
    private
        type(source_handle) :: handle
        type(predicate) :: p
    contains
        procedure, pass(this), public :: get_iterator => where_get_iterator
        final :: where_finalize
    end type

    type, extends(iterator) :: where_iterator
    private
        class(where_query), pointer :: query => null()
        class(iterator), allocatable :: source_iterator
    contains
        procedure, pass(this), public :: move_next => where_move_next
        procedure, pass(this), public :: reset => where_reset
        final :: where_iterator_finalize
    end type
    
    interface predicate
        module procedure :: predicate_new
    end interface

    interface operator(.where.)
        module procedure :: where_iterable
        module procedure :: where_array
    end interface
    
    interface where
        module procedure :: where_iterable
        module procedure :: where_array
    end interface
    
contains

    function predicate_new(proc) result(p)
        procedure(where_predicate) :: proc
        type(predicate) :: p

        p%apply => proc
    end function

    function where_iterable(source, p) result(res)
        class(iterable), target, intent(in) :: source
        type(predicate), intent(in) :: p
        type(where_query) :: res

        call res%handle%borrow(source)
        res%p = p
    end function

    function where_array(values, p) result(res)
        class(*), intent(in)            :: values(:)
        type(predicate), intent(in)     :: p
        type(where_query) :: res

        call res%handle%own(array(values))
        res%p = p
    end function

    function where_get_iterator(this) result(it)
        class(where_query), target, intent(in) :: this
        class(iterator), allocatable :: it
        !private
        type(where_iterator), allocatable :: tmp
        class(iterable), pointer :: source

        allocate(where_iterator :: it)
        select type(it)
        type is (where_iterator)
            it%query => this
            source => this%handle%get()

            if (associated(source)) then
                it%source_iterator = source%get_iterator()
            end if
        end select
    end function

    logical function where_move_next(this)
        class(where_iterator), intent(inout) :: this

        where_move_next = .false.
        nullify(this%current)
        if (.not. associated(this%query)) return
        if (.not. allocated(this%source_iterator)) return

        do while (this%source_iterator%move_next())
            if (associated(this%query%p%apply)) then
                if (this%query%p%apply(this%source_iterator%current)) then
                    this%current => this%source_iterator%current
                    where_move_next = .true.
                    return
                end if
            end if
        end do
    end function

    subroutine where_reset(this)
        class(where_iterator), intent(inout) :: this

        nullify(this%current)

        if (allocated(this%source_iterator)) then
            call this%source_iterator%reset()
        end if
    end subroutine

    subroutine where_iterator_finalize(this)
        type(where_iterator), intent(inout) :: this

        nullify(this%current)
        nullify(this%query)

        if (allocated(this%source_iterator)) then
            deallocate(this%source_iterator)
        end if
    end subroutine

    subroutine where_finalize(this)
        type(where_query), intent(inout) :: this

        if (associated(this%p%apply)) nullify(this%p%apply)
    end subroutine
    
    subroutine predicate_finalize(this)
        type(predicate), intent(inout) :: this

        if (associated(this%apply)) nullify(this%apply)
    end subroutine
end module
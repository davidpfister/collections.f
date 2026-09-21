module collections_common
    implicit none; private

    public :: ssize, function_predicate, predicate, &
        function_reducer, reducer
    
    abstract interface
        logical function function_predicate(value)
            implicit none
            class(*), intent(in) :: value
        end function
    end interface
    
    type :: predicate
        procedure(function_predicate), pointer, nopass :: apply => null()
    contains
        final :: predicate_finalize
    end type
    
    interface predicate
        module procedure :: predicate_new
    end interface

    abstract interface
        function function_reducer(first, second) result(value)
            import
            implicit none
            class(*), intent(in) :: first
            class(*), intent(in) :: second
            class(*), allocatable :: value
        end function
    end interface

    type :: reducer
    private
        procedure(function_reducer), pointer, nopass :: apply => null()
    contains
        final :: reducer_finalize
    end type

    interface reducer
        module procedure reducer_new
    end interface
contains

    function predicate_new(proc) result(res)
        procedure(function_predicate) :: proc
        type(predicate) :: res

        res%apply => proc
    end function
    
    function reducer_new(p) result(res)
        procedure(function_reducer)   :: p
        type(reducer) :: res

        res%apply => p
    end function

    pure integer function ssize(x) result(res)
        class(*), dimension(..), intent(in), optional :: x
        res = 0
        if (present(x)) res = size(x)
    end function
    
    subroutine predicate_finalize(this)
        type(predicate), intent(inout) :: this

        if (associated(this%apply)) nullify(this%apply)
    end subroutine
    
    subroutine reducer_finalize(this)
        type(reducer), intent(inout) :: this

        if (associated(this%apply)) nullify(this%apply)
    end subroutine
end module
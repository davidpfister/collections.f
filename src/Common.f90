module collections_common
    implicit none; private

    public :: ssize, function_predicate, predicate
    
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

contains

    function predicate_new(proc) result(res)
        procedure(function_predicate) :: proc
        type(predicate) :: res

        res%apply => proc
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
end module
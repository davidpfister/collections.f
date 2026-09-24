module collections_common
    implicit none; private

    public :: ssize, function_predicate, predicate, &
        function_reducer, reducer, &
        function_selector, selector
    
    abstract interface
        logical function function_predicate(value)
            implicit none
            class(*), intent(in) :: value
        end function
    end interface
    
    type :: predicate
        procedure(function_predicate), pointer, nopass :: apply => null()
    contains
		procedure, pass(this), public :: associated => predicate_associated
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
        procedure(function_reducer), pointer, nopass :: apply => null()
    contains
		procedure, pass(this), public :: associated => reducer_associated
        final :: reducer_finalize
    end type

    interface reducer
        module procedure reducer_new
    end interface

     abstract interface
        function function_selector(value) result(res)
            implicit none
            class(*), intent(in) :: value
            class(*), allocatable :: res
        end function
    end interface

    type :: selector
        procedure(function_selector), pointer, nopass :: apply => null()
    contains
        procedure, pass(this), public :: associated => selector_associated
        final :: selector_finalize
    end type

    interface selector
        module procedure :: selector_new
    end interface

contains

    function predicate_new(proc) result(res)
        procedure(function_predicate) :: proc
        type(predicate) :: res

        res%apply => proc
    end function

    logical function predicate_associated(this) result(res)
        use, intrinsic :: iso_c_binding
        class(predicate), intent(in) :: this
        
        !bug in gfortran with `associated`
        res = c_associated(c_funloc(this%apply))
    end function
    
    function reducer_new(p) result(res)
        procedure(function_reducer)   :: p
        type(reducer) :: res

        res%apply => p
    end function

    logical function reducer_associated(this) result(res)
        use, intrinsic :: iso_c_binding
        class(reducer), intent(in) :: this
        
        !bug in gfortran with `associated`
        res = c_associated(c_funloc(this%apply))
    end function

    pure integer function ssize(x) result(res)
        class(*), dimension(..), intent(in), optional :: x
        res = 0
        if (present(x)) res = size(x)
    end function
    
    subroutine predicate_finalize(this)
        type(predicate), intent(inout) :: this

        nullify(this%apply)
    end subroutine
    
    subroutine reducer_finalize(this)
        type(reducer), intent(inout) :: this

        nullify(this%apply)
    end subroutine

    function selector_new(proc) result(res)
        procedure(function_selector) :: proc
        type(selector) :: res

        res%apply => proc
    end function

    logical function selector_associated(this) result(res)
        use, intrinsic :: iso_c_binding
        class(selector), intent(in) :: this
        
        !bug in gfortran with `associated`
        res = c_associated(c_funloc(this%apply))
    end function

    subroutine selector_finalize(this)
        type(selector), intent(inout) :: this

        nullify(this%apply)
    end subroutine
end module
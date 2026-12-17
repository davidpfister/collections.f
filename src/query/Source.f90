!> @file
!! @defgroup group_query_source Source
!! @ingroup group_query
!! Controls how queries hold on to their source sequences.
!!
!! Every query stores its source in a `source_handle`. A handle either owns a
!! private copy of the source or references an iterable that lives elsewhere.
!!
!! Owning is the default. It makes queries safe to build from temporary
!! expressions, such as the result of another query or a function call, without
!! the caller having to keep the source alive. The cost is a copy of the source
!! and the fact that later modifications of the original are not observed.
!!
!! Borrowing is requested explicitly by wrapping an iterable with `borrow`. The
!! query then references the original iterable: no copy is made, and changes to
!! the original are visible the next time the query is traversed. The caller is
!! responsible for keeping the original alive, and preferably declared with the
!! `target` attribute, for as long as the query is used.
!!
!! Features:
!! - `borrow` marks an iterable as borrowed when passed to a query operator;
!! - `borrowed_iterable` carries the borrowed reference to the operator;
!! - `source_handle` stores an owned or borrowed source inside a query.
!!
!! `borrow` is re-exported by @ref group_query. `source_handle` is intended for
!! implementers of new query types.
!!
!! @section source_examples Examples
!!
!! Borrowing a collection so that the query observes later changes:
!!
!! @code{.f90}
!! type(list_int32), target :: values
!! class(iterable), allocatable :: query
!!
!! values = list_int32([1, 2, 3])
!! query = borrow(values) .where. predicate(is_odd)
!! call values%add(5)
!! ! query yields 1, 3, 5
!! ...
!! @endcode
!!
!! Borrowing avoids copying a large source that is queried repeatedly:
!!
!! @code{.f90}
!! type(set_string), target :: words
!!
!! query = .distinct. (borrow(words))
!! ...
!! @endcode
!!
!! Storing a source inside a custom query type:
!!
!! @code{.f90}
!! type, extends(iterable) :: my_query
!!     type(source_handle) :: handle
!! contains
!!     procedure :: get_iterator => my_get_iterator
!! end type
!! ...
!! call res%handle%own(source)           ! owned copy
!! call res%handle%borrow(wrapped%get()) ! borrowed reference
!! ...
!! src => this%handle%get()
!! it%source_iterator = src%get_iterator()
!! ...
!! @endcode
module collections_query_source
    use collections_iterable, only : iterable
    use collections_array

    implicit none; private

    public :: source_handle, borrowed_iterable, borrow

    !> Reference to an iterable that a query should borrow rather than copy.
    !!
    !! A `borrowed_iterable` is created by `borrow` and passed directly to a query
    !! operator or function. Its only role is to select the borrowing overload of the
    !! operator, which then stores the referenced iterable in its `source_handle`
    !! without copying it.
    !!
    !! The wrapper does not own the iterable it references and never deallocates it.
    !!
    !! @section borrowed_iterable_examples Examples
    !!
    !! @code{.f90}
    !! query = borrow(values) .take. 3
    !! ...
    !! @endcode
    !!
    !! @ingroup group_query_source
    type :: borrowed_iterable
        class(iterable), pointer :: source => null()
    contains
        !> Returns the referenced iterable.
        !! @ingroup group_query_source
        procedure, pass(this), public   :: get => borrowed_iterable_get
        final :: borrowed_iterable_finalize
    end type

    !> Storage for the source sequence of a query.
    !!
    !! A `source_handle` holds either an owned copy of an iterable or a pointer to a
    !! borrowed one. `own` and `borrow` replace any previously stored source, and
    !! `get` returns the current source regardless of how it is stored. An owned
    !! source is released when the handle is finalized; a borrowed source is never
    !! deallocated by the handle.
    !!
    !! Query types embed one handle per source sequence and use `get` when they
    !! create their iterators.
    !!
    !! @section source_handle_examples Examples
    !!
    !! @code{.f90}
    !! type(source_handle) :: handle
    !! class(iterable), pointer :: src
    !!
    !! call handle%own(list_int32([1, 2, 3]))
    !! src => handle%get()
    !! ...
    !! @endcode
    !!
    !! @ingroup group_query_source
    type :: source_handle
        private
        class(iterable), pointer :: source => null()
        class(iterable), allocatable :: owned_source
    contains
        !> Stores a reference to an iterable owned elsewhere.
        !! @ingroup group_query_source
        procedure, pass(this), public   :: borrow => source_borrow
        !> Stores a private copy of an iterable.
        !! @ingroup group_query_source
        procedure, pass(this), public   :: own => source_own
        !> Returns the stored source, whether owned or borrowed.
        !! @ingroup group_query_source
        procedure, pass(this), public   :: get => source_get
        procedure, pass(this), private  :: clear => source_clear
        final :: source_finalize
    end type

    !> Marks an iterable as borrowed by the query it is passed to.
    !!
    !! By default, query operators copy iterable sources. Passing `borrow(source)`
    !! instead makes the query reference `source` directly, so that no copy is made
    !! and later changes to `source` are visible through the query.
    !!
    !! The referenced iterable must outlive every query built from it, and should be
    !! declared with the `target` attribute.
    !!
    !! @b Supported forms
    !! @code{.f90}
    !! query = borrow(source) .where. p
    !! query = where(borrow(source), p)
    !! ...
    !! @endcode
    !!
    !! @ingroup group_query_source
    interface borrow
        module procedure :: borrowed_iterable_new
    end interface

contains

    !> Creates a borrowed reference to an iterable.
    !!
    !! @param[in] source
    !! Iterable to reference. It is not copied, and it must remain alive for as long
    !! as any query built from the result is used.
    !!
    !! @return A `borrowed_iterable` referencing `source`.
    !!
    !! @ingroup group_query_source
    function borrowed_iterable_new(source) result(that)
        class(iterable), target, intent(in) :: source
        type(borrowed_iterable) :: that

        that%source => source
    end function

    !> Returns the iterable referenced by a borrowed wrapper.
    !!
    !! @param[in] this
    !! Borrowed wrapper.
    !!
    !! @return Pointer to the referenced iterable, or a disassociated pointer if no
    !! iterable has been assigned.
    !!
    !! @ingroup group_query_source
    function borrowed_iterable_get(this) result(res)
        class(borrowed_iterable), target, intent(in) :: this
        class(iterable), pointer :: res

        res => this%source
    end function

    !> Stores a reference to an iterable owned elsewhere.
    !!
    !! Any previously stored source is released first. The handle keeps a pointer to
    !! `source`, which must outlive the handle.
    !!
    !! @param[inout] this
    !! Handle receiving the source.
    !! @param[in] source
    !! Iterable to reference.
    !!
    !! @ingroup group_query_source
    subroutine source_borrow(this, source)
        class(source_handle), intent(inout) :: this
        class(iterable), target, intent(in) :: source

        call source_clear(this)

        this%source => source
    end subroutine

    !> Stores a private copy of an iterable.
    !!
    !! Any previously stored source is released first. The handle allocates its own
    !! copy of `source`; later changes to `source` do not affect the handle.
    !!
    !! @param[inout] this
    !! Handle receiving the source.
    !! @param[in] source
    !! Iterable to copy.
    !!
    !! @ingroup group_query_source
    subroutine source_own(this, source)
        class(source_handle), target, intent(inout) :: this
        class(iterable), intent(in) :: source

        call source_clear(this)

        allocate(this%owned_source, source=source)
    end subroutine

    !> Returns the source stored in a handle.
    !!
    !! @param[in] this
    !! Handle to query.
    !!
    !! @return Pointer to the owned copy if the handle owns its source, otherwise to
    !! the borrowed iterable. The pointer is disassociated when no source is stored.
    !!
    !! @ingroup group_query_source
    function source_get(this) result(res)
        class(source_handle), target, intent(in) :: this
        class(iterable), pointer :: res

        if (allocated(this%owned_source)) then
            res => this%owned_source
        else
            res => this%source
        end if
    end function

    subroutine source_clear(this)
        class(source_handle), intent(inout) :: this

        nullify(this%source)
        if (allocated(this%owned_source)) deallocate(this%owned_source)
    end subroutine

    subroutine borrowed_iterable_finalize(this)
        type(borrowed_iterable), intent(inout) :: this

        nullify(this%source)
    end subroutine

    subroutine source_finalize(this)
        type(source_handle), intent(inout) :: this

        call this%clear()
    end subroutine
end module

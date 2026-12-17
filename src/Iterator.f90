!> @file
!! @defgroup group_iterator Iterator
!! Defines the abstract iterator contract used to traverse collection elements.
!!
!! The module provides the common interface implemented by concrete iterators.
!! An iterator maintains a reference to its current element and exposes operations
!! for advancing through a sequence and resetting the traversal.
!!
!! Concrete iterator implementations are responsible for defining the traversal
!! semantics appropriate to their underlying collection or query.
!!
!! @section iterator_examples Examples
!!
!! A concrete collection provides an iterator through its own API. Client code
!! can then traverse the elements through the common iterator interface:
!!
!! @code{.f90}
!! class(iterator), allocatable :: it
!!
!! it = collection%get_iterator()
!! do while (it%move_next())
!!     ! Process the current element.
!!     call process(it%current)
!! end do
!! ...
!! @endcode
!!
!! An iterator can be reset and traversed again:
!!
!! @code{.f90}
!! call it%reset()
!!
!! do while (it%move_next())
!!     call process(it%current)
!! end do
!! ...
!! @endcode
module collections_iterator
    implicit none; private

    !> Common interface for iterators over collection elements.
    !!
    !! An iterator represents the state of a traversal over a sequence of
    !! elements. Concrete iterator types extend this abstract type and provide
    !! implementations of the traversal operations.
    !!
    !! The iterator exposes its current element through `current`.
    !! A call to `move_next` advances the iterator and reports
    !! whether an element is available. `reset` restarts the
    !! traversal according to the concrete iterator's semantics.
    !!
    !! Iterators are normally obtained from an object implementing the
    !! `iterable` abstraction rather than constructed directly by application
    !! code.
    !!
    !! @section iterator_type_examples Examples
    !!
    !! A concrete iterator stores its traversal state and implements the two
    !! deferred procedures:
    !!
    !! @code{.f90}
    !! type, extends(iterator) :: countdown_iterator
    !!     integer :: remaining = 0
    !!     integer, allocatable :: value
    !! contains
    !!     procedure :: move_next => countdown_move_next
    !!     procedure :: reset => countdown_reset
    !! end type
    !!
    !! logical function countdown_move_next(this) result(res)
    !!     class(countdown_iterator), target, intent(inout) :: this
    !!
    !!     res = this%remaining > 0
    !!     nullify(this%current)
    !!     if (.not. res) return
    !!     this%value = this%remaining
    !!     this%current => this%value
    !!     this%remaining = this%remaining - 1
    !! end function
    !! ...
    !! @endcode
    !!
    !! @ingroup group_iterator
    type, abstract, public :: iterator
        private

        !> Reference to the element currently selected by the iterator.
        !!
        !! After a successful call to `move_next`, `current`
        !! references the element selected by the iterator. If `move_next`
        !! reports that no element is available, the iterator does not expose
        !! a valid current element.
        !!
        !! The pointer is used so that concrete iterators can expose their
        !! current element without requiring a copy.
        class(*), pointer, public :: current => null()

    contains
        procedure(move_next_x), deferred    :: move_next
        procedure(reset_x), deferred        :: reset
    end type

    !> Advances the iterator to the next element.
    !!
    !! A successful call positions `current` on the next
    !! element and returns `.true.`. When no further element is available,
    !! the procedure returns `.false.`.
    !!
    !! Concrete iterator implementations define how the traversal proceeds.
    !!
    !! @param[inout] this Iterator whose traversal state is advanced.
    !! @return `.true.` if the iterator successfully advances to an element;
    !! `.false.` if the sequence has been exhausted.
    !!
    !! @ingroup group_iterator
    abstract interface
        logical function move_next_x(this)
            import :: iterator
            implicit none
            class(iterator), target, intent(inout) :: this
        end function
    end interface

    !> Resets the iterator traversal.
    !!
    !! The concrete iterator restores its traversal state to its initial
    !! position. The exact position represented after reset is defined by
    !! the concrete implementation; clients should call `move_next`
    !! before accessing `current`.
    !!
    !! @param[inout] this Iterator whose traversal state is reset.
    !!
    !! @ingroup group_iterator
    abstract interface
        subroutine reset_x(this)
            import :: iterator
            implicit none
            class(iterator), intent(inout) :: this
        end subroutine
    end interface

end module

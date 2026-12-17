!> @file
!! @defgroup group_collections Collections
!! Single entry point to the concrete collections and their core abstractions.
!!
!! `collections` re-exports every generated collection module together with
!! the abstractions they are built on, so that application code can use any
!! collection with a single `use` statement.
!!
!! Features:
!! - `list_<T>`: ordered, indexed, growable sequence;
!! - `deque_<T>`: double-ended queue;
!! - `queue_<T>`: first-in, first-out queue;
!! - `stack_<T>`: last-in, first-out stack;
!! - `set_<T>`: unordered collection of unique elements;
!! - `map_<K>_<V>`: hash map from keys to values;
!! - `iterator` and `iterable`, the traversal abstractions shared by all
!!   collections and queries;
!! - `object`, `equatable` and `.equals.`, the base abstractions for
!!   user-defined element types.
!!
!! Each collection is generated for the element types `int8`, `int16`,
!! `int32`, `int64`, `real32`, `real64`, `complex32`, `complex64`, `logical`,
!! `string`, `object`, `equatable` and `any` (unlimited polymorphic). The
!! `real128` and `complex128` variants are available when the library is
!! compiled with `_R16` defined. Maps are generated for every combination of
!! key and value types.
!!
!! The query operators are not re-exported here; use @ref group_query
!! (`collections_query`) for them. The include file `collections.inc` uses
!! both modules and adds shorthand macros such as `list(int32)`.
!!
!! @section collections_examples Examples
!!
!! Using several collections through the umbrella module:
!!
!! @code{.f90}
!! use collections
!!
!! type(list_int32) :: values
!! type(set_string) :: names
!! type(map_string_int32) :: ages
!!
!! values = list_int32([3, 1, 2])
!! call names%add('Ada')
!! call ages%add('Ada', 36)
!! ...
!! @endcode
!!
!! Combining collections with queries:
!!
!! @code{.f90}
!! use collections
!! use collections_query
!!
!! type(list_int32) :: evens
!!
!! evens = list_int32(values .where. predicate(is_even))
!! ...
!! @endcode
!!
!! Writing an algorithm once for every collection:
!!
!! @code{.f90}
!! integer function count_matches(source, p)
!!     class(iterable), intent(in) :: source
!!     type(predicate), intent(in) :: p
!!     ...
!! end function
!! ...
!! @endcode
module collections
    !collections
    use collections_deque
    use collections_list
    use collections_map
    use collections_queue
    use collections_set
    use collections_stack
    !iterator
    use collections_iterator, only : iterator
    use collections_iterable, only: iterable
    !objects
    use collections_object, only: object
    use collections_equatable, only: equatable, operator(.equals.)

    implicit none; public
end module

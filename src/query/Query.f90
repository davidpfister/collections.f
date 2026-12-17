!> @file
!! @defgroup group_query Query
!! Provides composable, lazily evaluated LINQ-style queries over iterables.
!!
!! `collections_query` is the single entry point to the query framework. It
!! re-exports the query operators together with the helper types they rely on,
!! so that a query pipeline can be written with a single `use` statement.
!!
!! A query combines a source sequence with an operation. Queries are themselves
!! `iterable`, so the result of one query can be used as the source of another
!! query, consumed by a terminal operation of `iterable` (`count`, `first`,
!! `sum`, ...), or materialized into a concrete collection.
!!
!! Features:
!! - filtering with `.where.` and `.distinct.`;
!! - projection with `.select.`;
!! - partitioning with `.skip.`, `.take.`, `.skipwhile.` and `.takewhile.`;
!! - reordering with `.reverse.`;
!! - combination with `.concat.`;
!! - adaptation of native arrays (`array`) and borrowed sources (`borrow`);
!! - callback wrappers `predicate`, `selector` and `reducer`.
!!
!! Every operation is available both as a defined operator (`.where.`) and as a
!! generic function (`where`). All queries share the following semantics:
!! - **Deferred execution.** Building a query does not traverse its source.
!!   Elements are produced on demand while an iterator advances, and every call
!!   to `get_iterator` starts an independent traversal.
!! - **Ownership.** A query stores its own copy of an iterable or array source,
!!   so it remains valid when the original goes out of scope, and later changes
!!   to the original are not visible through it. Wrapping an iterable with
!!   `borrow` makes the query reference the original instead (see
!!   @ref group_query_source).
!! - **Polymorphic elements.** Elements are exposed through `iterator%current`
!!   as `class(*)` values and are normally accessed with `select type`.
!!
!! Defined binary operators have the lowest precedence in Fortran and associate
!! from left to right, so pipelines read naturally from left to right. Array
!! constructors used as the first operand must be enclosed in parentheses.
!! Unary operators (`.distinct.`, `.reverse.`) bind tighter than binary ones.
!!
!! The zip operation is provided by a separate module, `collections_query_zip`
!! (see @ref group_query_zip), and is not re-exported by this module.
!!
!! @section query_examples Examples
!!
!! Filtering an array:
!!
!! @code{.f90}
!! use collections_query
!!
!! class(iterable), allocatable :: query
!!
!! query = ([1, 2, 3, 4, 5, 6]) .where. predicate(is_even)
!! ! 2, 4, 6
!! ...
!! @endcode
!!
!! Chaining several operations:
!!
!! @code{.f90}
!! query = ([1, 2, 3, 4, 5, 6]) &
!!       .where.  (predicate(is_even)) &
!!       .select. (selector(square_integer)) &
!!       .take.   2
!! ! 4, 16
!! ...
!! @endcode
!!
!! Consuming a query with a terminal operation, or materializing it into a
!! collection:
!!
!! @code{.f90}
!! type(list_int32) :: evens
!! integer :: n
!!
!! query = ([1, 2, 3, 4, 5, 6]) .where. predicate(is_even)
!! n = query%count()          ! 3
!! evens = list_int32(query)  ! [2, 4, 6]
!! ...
!! @endcode
!!
!! Querying a collection without copying it:
!!
!! @code{.f90}
!! type(list_int32), target :: values
!!
!! values = list_int32([5, 3, 8, 1])
!! query = borrow(values) .where. predicate(is_even)
!! call values%add(10)        ! visible through query: 8, 10
!! ...
!! @endcode
module collections_query
    use collections_common, only: predicate, reducer, selector
    use collections_array, only: array
    use collections_query_source, only: borrow
    !query operators
    use collections_query_concat, only: operator(.concat.), concat
    use collections_query_distinct, only: operator(.distinct.), distinct
    use collections_query_reverse, only: operator(.reverse.), reverse
    use collections_query_select, only: operator(.select.), select
    use collections_query_skip, only: operator(.skip.), skip
    use collections_query_skip_while, only: operator(.skipwhile.), skipwhile
    use collections_query_take, only: operator(.take.), take
    use collections_query_take_while, only: operator(.takewhile.), takewhile
    use collections_query_where, only: operator(.where.), where
    use collections_query_zip, only: operator(.zip.), zip
    implicit none; public
end module

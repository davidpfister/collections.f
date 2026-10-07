!> @file
!! @defgroup group_collections Collections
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

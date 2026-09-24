module collections_query
    use collections_common,             only: predicate, reducer, selector
    use collections_array,              only: array
    use collections_query_source,       only: borrow
    !query operators
    use collections_query_concat,       only: operator(.concat.), concat
    use collections_query_distinct,     only: operator(.distinct.), distinct
    use collections_query_reverse,      only: operator(.reverse.), reverse
    use collections_query_select,       only: operator(.select.), select
    use collections_query_skip,         only: operator(.skip.), skip
    use collections_query_skip_while,   only: operator(.skipwhile.), skipwhile
    use collections_query_take,         only: operator(.take.), take
    use collections_query_take_while,   only: operator(.takewhile.), takewhile
    use collections_query_where,        only: operator(.where.), where
    
    implicit none; public
end module
!Agreed. I would freeze the roadmap with that adjustment.
!
!Phase 0 is therefore not really a development phase anymore. The architecture is already established:
!
!- `iterable` is the common source abstraction.
!- `iterator` is the common traversal abstraction.
!- All existing containers derive from `iterable`.
!- `get_iterator` is a subroutine because the iterator result cannot be used for overload resolution.
!- Query objects themselves derive from `iterable`.
!- Queries expose their data through `class(*)`, with strong typing recovered at the unary/terminal boundary.
!- Operators are used for binary query transformations such as `.where.`, while unary operations remain type-bound procedures.
!
!What remains of Phase 0 is:
!
!1. The 1-D array adapter.
!2. The complete `where` implementation.
!3. Tests proving that both containers and arrays can be used interchangeably as query sources.
!4. Tests for borrowed versus owned array sources, particularly `[1,2,3] .where. predicate()`.
!
!Then I would freeze the actual implementation roadmap as:
!
!**Phase 1 — Filtering and projection**
!
!`where`, `select`, `count`, `any`, `all`, `contains`, `first`, `first_or_default`, `last`, `single`.
!
!**Phase 2 — Taking and skipping**
!
!`take`, `skip`, `take_while`, `skip_while`.
!
!**Phase 3 — Materialization**
!
!`to_array`, `to_list`, `to_set`.
!
!**Phase 4 — Aggregation**
!
!`sum`, `product`, `min`, `max`, `average`, and eventually `min_by` / `max_by`.
!
!**Phase 5 — Set and sequence operations**
!
!`distinct`, `concat`, `union`, `intersect`, `except`.
!
!**Phase 6 — Ordering**
!
!`order_by`, `order_by_descending`, `then_by`, `then_by_descending`.
!
!This is the point where the core LINQ-like functionality is mature.
!
!**Phase 7 — Convenience utilities**
!
!Move `append`, `prepend`, `reverse`, `zip`, `sequence_equal`, `default_if_empty`, `repeat`, `range`, etc. here, immediately after ordering.
!
!I would not implement all of Phase 7. We can stop once we have the handful of utilities that actually prove useful in real Fortran code.
!
!**Phase 8+ — Deferred**
!
!`select_many`, joins, grouping, lookup, etc. These should not constrain the initial architecture.
!
!One additional point I would make explicit now: **we should not introduce a LINQ-specific base class.** The existing `iterable` hierarchy is sufficient. A query is simply another `iterable`, which means composition falls out naturally:
!
!```fortran
!q = source .where. predicate
!q = q .select. selector
!q = q .take. 10
!```
!
!Each operator only needs to know that its left-hand side is an `iterable`.
!
!For the immediate work, I would therefore focus exclusively on the array adapter and a proper `where` implementation. Once those are tested, we have the reference implementation for how all subsequent lazy query operators should be structured.
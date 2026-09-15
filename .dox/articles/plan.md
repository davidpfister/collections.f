Given the architecture we've settled on, I would not try to reproduce LINQ literally. The useful part of LINQ is the query model, not the name or the exact API.

Fortran also gives us a natural vocabulary: `filter`, `map`, `reduce`, `take`, etc. are clearer than LINQ terminology.

For a complete implementation, I would divide it into three groups.

### 1. Core query operators

These are the operators that transform an `iterable` into another `iterable`:

| Operation | Fortran proposal | Operator/procedure |
|---|---|---|
| Filter | `where` | `.where.` |
| Transform | `select` / `map` | `.select.` |
| Concatenate | `concat` | `.concat.` |
| Skip first N | `skip` | `.skip.` |
| Take first N | `take` | `.take.` |
| Skip while | `skip_while` | `.skip_while.` |
| Take while | `take_while` | `.take_while.` |
| Distinct | `distinct` | `.distinct.` |
| Reverse | `reverse` | `.reverse.` |
| Zip | `zip` | `.zip.` |

The important architectural rule is the one we already established:

> Binary operations become operators; unary operations remain procedures.

So:

```fortran
q = source .where. predicate
q = source .select. transform
q = source .concat. other
```

while:

```fortran
list = q%to_list()
n    = q%count()
flag = q%is_empty()
```

### 2. Terminal operations

These consume an iterable rather than producing another iterable.

I would consider these essential:

```text
count()
is_empty()
contains(value)
any()
all(predicate)
none(predicate)
first()
last()
single()
first_or_default()
last_or_default()
single_or_default()
```

Then aggregation:

```text
sum()
product()
min()
max()
average()
```

And the more general operation:

```text
reduce()
```

which would allow things such as:

```fortran
result = q%reduce(...)
```

`reduce` is particularly useful in Fortran because it can cover many aggregations without having to create an enormous collection of specialized procedures.

### 3. Materialization

This is where the lazy query becomes an actual container.

I would have:

```text
q%to_list()
q%to_set()
q%to_array()
```

The first two are particularly useful because you already have `list` and `set`.

For example:

```fortran
result = (numbers .where. is_positive)%to_list()
```

or:

```fortran
result = (numbers .where. is_positive)%to_set()
```

This gives the whole system a very clean distinction:

```text
iterable
   │
   ├── container
   │     ├── list
   │     ├── set
   │     └── map values/keys
   │
   └── query
         ├── where
         ├── select
         ├── take
         ├── skip
         ├── concat
         └── ...
```

And every query remains an `iterable`, so queries compose indefinitely.

### I would add ordering later

Ordering is useful but substantially more complicated:

```text
order_by()
then_by()
reverse()
```

The first two are particularly awkward with the current type-erased iterator because a comparison needs to understand the actual element type.

I'd therefore postpone ordering until the basic architecture has proven itself.

### A more Fortran-like name

I would avoid `LINQ` as the library name.

My first choice would be:

**`fx_query`**

It describes exactly what we're building and doesn't tie the implementation to Microsoft's terminology.

For example:

```fortran
use fx_query, only : operator(.where.), operator(.select.)

q = numbers .where. is_positive
```

Another possibility is:

**`fx_iter`**

This is shorter and very Fortran-ish, but it puts the emphasis on iteration rather than querying.

I also like:

**`fx_sequence`**

because the abstraction is really a lazy sequence pipeline:

```fortran
q = numbers .where. is_positive .select. square
```

However, `sequence` could be confused with mathematical sequences.

So my ranking would be:

```text
fx_query       ← best overall
fx_iter        ← shortest / most Fortran-like
fx_sequence    ← conceptually accurate
fx_linq        ← technically clear, but unnecessarily .NET-flavored
```

I would choose `fx_query`.

There is one architectural issue I would resolve before implementing all of these: **how typed queries are represented**. If every query exposes only `class(*)` through `iterator%current`, then every terminal operation and every chained transformation will repeatedly encounter `select type`. That works, but it would make ordinary code unnecessarily cumbersome.

The next design step should therefore be `select`, because it forces us to decide whether the query pipeline remains completely type-erased or whether we preserve the element type through the query objects. That decision affects almost every operator above.
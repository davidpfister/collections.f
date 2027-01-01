# Quickstart Guide {#quickstart}

This guide introduces the Fortran Collections library through a small set of examples. It assumes that the library has already been built and is available to your Fortran compiler.

## Your first collection

The library provides strongly typed collections such as lists, sets, queues, stacks, deques, and maps.

For example, a list of 32-bit integers can be created directly from an array:

```fortran
program quickstart
    use collections
    use, intrinsic :: iso_fortran_env, only : i4 => int32

    implicit none

    type(list_int32) :: numbers

    numbers = list_int32([1_i4, 2_i4, 3_i4, 4_i4, 5_i4])

end program
...
```

The concrete collection type determines the type of its elements. The same pattern is available for the supported intrinsic types and the other collection types.

### Shorthand declarations

The include file `collections.inc` defines macros that let you write the element type as an argument, so `list(int32)` stands for `list_int32`:

```fortran
program quickstart
    use collections
    use collections_query
#include "collections.inc"
    use, intrinsic :: iso_fortran_env, only : i4 => int32

    implicit none

    type(list(int32)) :: numbers
    type(map(string,int32)) :: ages

    numbers = list(int32)([1_i4, 2_i4, 3_i4, 4_i4, 5_i4])
    call ages%add('Ada', 36_i4)

end program
...
```

The same shorthand exists for `deque`, `queue`, `stack` and `map`. For sets it is `hashset(string)`, which stands for `set_string`, so that it does not conflict with the `set` method of lists. Preprocessing must be enabled (`-cpp` for gfortran, `-fpp` for ifx). Do not put a space after the comma in `map(string,int32)`: gfortran keeps it, which splits the generated type name.

The macros are case-sensitive and replace every matching lowercase name followed by `(`.

The include file already contains the two `use` statements for the `collections` and `collections_query` modules. They are repeated here because `fpm` does not look for dependencies inside included files.

## Iterating over a collection

Collections implement the common `iterable` abstraction. An iterator can therefore be obtained from any collection:

```fortran
use collections_iterator, only : iterator

class(iterator), allocatable :: it

it = numbers%get_iterator()

do while (it%move_next())
    select type (value => it%current)
    type is (integer(i4))
        print *, value
    end select
end do
...
```

The iterator exposes its current element through the polymorphic `current` component.

An iterable can be traversed more than once. Calling `reset()` on an iterator returns it to its initial position.

## Filtering with `where`

Queries operate on iterables. A `where` query keeps only the elements satisfying a predicate.

For example, suppose we want only the even numbers:

```fortran
use collections_query_where

class(iterable), allocatable :: query

query = numbers .where. (predicate(is_even))
...
```

The predicate is an ordinary Fortran procedure:

```fortran
logical function is_even(value)
    class(*), intent(in) :: value

    select type (value)
    type is (integer(i4))
        is_even = mod(value, 2_i4) == 0_i4
    class default
        is_even = .false.
    end select
end function
...
```

The result is itself an `iterable`, so it can be passed to another query.

## Transforming elements with `select`

`select` transforms every element of a sequence using a selector.

For example, the following query doubles every value:

```fortran
use collections_query_select

query = numbers .select. (selector(double_value))
...
```

with:

```fortran
function double_value(value) result(result)
    class(*), intent(in) :: value
    class(*), allocatable :: result

    select type (value)
    type is (integer(i4))
        allocate(result, source=2_i4 * value)
    class default
        error stop "Unexpected value type"
    end select
end function
...
```

The selector can also change the element type. Queries are therefore not restricted to transforming a collection into another collection of the same type.

## Chaining queries

The main strength of the query API is that operations can be chained.

For example:

```fortran
query = (numbers) &
    .where. (predicate(is_even)) &
    .select. (selector(double_value))
...
```

This represents the sequence:

```text
1  2  3  4  5
   |
   v
2     4
   |
   v
4     8
```

Each query produces another iterable, which can be used directly as the source of the next query.

## Limiting a sequence

`skip` and `take` operate on the position of elements in a sequence.

```fortran
query = numbers .skip. 2
...
```

skips the first two elements.

```fortran
query = numbers .take. 3
...
```

takes the first three elements.

They can be combined:

```fortran
query = (numbers) .skip. 1 .take. 3
...
```

The corresponding `skip_while` and `take_while` operations use a predicate instead of a fixed number of elements:

```fortran
query = (numbers) .skipwhile. (predicate(is_small))
...
```

and:

```fortran
query = (numbers) .takewhile. (predicate(is_small))
...
```

## Removing duplicates

`distinct` removes duplicate values while preserving the first occurrence:

```fortran
query = .distinct. numbers
...
```

It is a unary operator, so it can also participate directly in a query chain:

```fortran
query = .distinct. ((numbers) .where. (predicate(is_positive)))
...
```

## Reversing a sequence

`reverse` produces the elements in reverse order:

```fortran
query = .reverse. (numbers)
...
```

It can also be combined with other operations:

```fortran
query = .reverse. ((numbers) .where. (predicate(is_even)))
...
```

## Concatenating sequences

`concat` combines two sequences:

```fortran
query = (first) .concat. (second)
...
```

The resulting sequence contains all elements from `first`, followed by all elements from `second`.

The sources may be different iterable objects as long as their element types are compatible.

## Combining two sequences with `zip`

`zip` combines two sequences element by element. Its result is a sequence of tuples.

Given:

```fortran
integer(i4) :: first(3)  = [1_i4, 2_i4, 3_i4]
integer(i4) :: second(3) = [10_i4, 20_i4, 30_i4]
...
```

use:

```fortran
query = .zip. tuple(first, second)
...
```

The resulting sequence contains:

```text
(1, 10)
(2, 20)
(3, 30)
```

The operation stops when either source is exhausted.

A `zip_selector` can instead produce a value from each pair:

```fortran
query = (tuple(first, second)) .zip. (zip_selector(add_values))
...
```

For example, `add_values` produces:

```text
11
22
33
```

Arrays and iterables can be combined as sources.

## Terminal operations

Queries produce iterables, but eventually an application normally needs an actual result.

The iterable abstraction provides terminal operations such as:

```fortran
count()
is_empty()
include(value)
any()
all(predicate)
none(predicate)
first()
last()
single()
first_or_default()
last_or_default()
single_or_default()
sum()
product()
min()
max()
average()
reduce(reducer)
...
```

For example:

```fortran
n = query%count()
...
```

or:

```fortran
total = query%sum()
...
```

Predicates can be used for tests such as:

```fortran
has_even = query%any(predicate(is_even))
...
```

while `all` and `none` test whether all or no elements satisfy a predicate.

Operations such as `first`, `last`, and `single` are useful when a query is expected to produce a particular cardinality.

## Materializing a query

A query is an iterable. It can therefore be used directly to construct a concrete collection.

For example:

```fortran
type(list_int32) :: result

result = list_int32(query)
...
```

This materializes the query into a `list_int32`.

The same construction mechanism can be used with the other concrete collections:

```fortran
type(set_int32) :: result

result = set_int32(query)
...
```

and:

```fortran
type(stack_int32) :: result

result = stack_int32(query)
...
```

Collections can also be constructed directly from arrays:

```fortran
result = list_int32([1_i4, 2_i4, 3_i4])
...
```

This gives a convenient boundary between query processing and ordinary collection manipulation.

## Working with tuples

Tuples are used when a query needs to carry several values together.

A tuple can contain between two and eight elements:

```fortran
query = .zip. tuple(first, second)
...
```

The elements can be retrieved by position:

```fortran
select type (value => tuple_value%get(1))
type is (integer(i4))
    print *, value
end select
...
```

`at(index)` can be used when a pointer to the tuple element is required.

Tuples are particularly useful with `zip`, but can also be used as ordinary values in other collection and query operations.

## Putting it together

A typical query pipeline can therefore look like this:

```fortran
class(iterable), allocatable :: query
type(list_int32) :: result

result = list_int32( &
    (numbers) &
        .where.  (predicate(is_even)) &
        .select. (selector(double_value)) &
        .skip.   1 &
        .take.   2 &
)
...
```

The important idea is that every intermediate query is an `iterable`. Queries can consequently be composed without having to materialize each intermediate result into a concrete collection.

A more complete application might follow the same pattern:

```text
source collection
       |
       v
    where
       |
       v
    select
       |
       v
     skip
       |
       v
     take
       |
       v
   terminal operation
```

or materialize the final result:

```text
source collection
       |
       v
     query
       |
       v
 concrete collection
```

This separation between iterable sequences, query operations, terminal operations, and concrete collections is the central model of the library.
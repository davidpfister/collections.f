<!--! @mainpage -->
<h1 class="title">
    <span class="name">Collections</span>
    <br>
    <span class="text">Collections and fluent queries for Fortran</span>
    <br>
    <span class="tagline">
    A modern, type-safe collection and query library written in modern Fortran.
    </span>
</h1>
<br>

<div class="actions">
    <div class="action">
        <a class="button medium brand" href="index.html#autotoc_md2">Get Started</a>
    </div>
    <div class="action">
        <a class="button medium alt" href="topics.html">API</a>
    </div>
    <div class="action">
        <a class="button medium alt" href="https://github.com/">View on GitHub</a>
    </div>
</div>

# Introduction

<!-- ABOUT THE PROJECT -->
## About the Project

[![Fortran](https://img.shields.io/badge/_powered_by_Fortran-734f96?logo=fortran&logoColor=fff)](https://fortran-lang.org)

Fortran has always provided excellent support for numerical arrays, but application code often needs richer data structures: lists, queues, stacks, sets, maps, and composable operations over collections.

The standard language provides the building blocks required to implement these structures, but it does not provide a common collection abstraction or a query framework comparable to those found in other languages.

This project provides a collection library for modern Fortran built around a common `iterable` abstraction.

The library provides strongly typed collections together with composable, LINQ-style queries. Collections can be used directly as query sources, while query results are themselves iterable and can therefore participate in further operations.

The goal is to provide a natural collection-oriented programming model while remaining within standard Fortran and avoiding compiler-specific extensions.

The library is designed around a few fundamental concepts:

- `iterable` provides the common abstraction for objects that can be enumerated.
- `iterator` provides traversal over an iterable.
- Collections provide concrete storage and container semantics.
- Queries transform and combine iterables without requiring the source to be a particular concrete collection.
- Terminal operations consume an iterable and produce a final result.
- Polymorphic values allow the same query infrastructure to operate across different concrete types.

The library currently provides the following collections:

- `list`
- `deque`
- `queue`
- `stack`
- `set`
- `map`

It also provides a tuple type for grouping multiple values into a single object.

The query framework currently includes:

- `where`
- `select`
- `concat`
- `distinct`
- `reverse`
- `skip`
- `take`
- `skipwhile`
- `takewhile`
- `zip`

Queries can be chained freely. For example:

```fortran
query = ([1, 2, 3, 4, 5, 6]) &
      .where.   (predicate(is_even)) &
      .select.  (selector(square_integer)) &
      .take.    2
...
```

The result remains an `iterable` and can be passed to another query or materialized into a concrete collection.

Terminal operations are available directly on `iterable` and include:

- `count`
- `is_empty`
- `includes`
- `any`
- `all`
- `none`
- `first`
- `last`
- `single`
- `first_or_default`
- `last_or_default`
- `single_or_default`
- `sum`
- `product`
- `min`
- `max`
- `average`
- `reduce`

This makes it possible to express collection processing as a sequence of composable operations rather than manually managing intermediate containers and loops.

## Design principles

The library is built around a small number of principles.

### Standard Fortran

The implementation aims to remain within the Fortran standard and does not depend on compiler-specific extensions.

### Common iterable abstraction

Algorithms operate on `iterable` rather than on individual container types. A query therefore does not need to know whether its source is a list, queue, set, another query, or another iterable implementation.

### Composable queries

Query operations return iterables. The result of one operation can immediately become the input of another operation.

For example:

```fortran
query = source &
      .where.  (predicate(is_even)) &
      .select. (selector(square_integer)) &
      .skip.   2 &
      .take.   5
...
```

### Strongly typed collections

Concrete collections are generated for the supported Fortran intrinsic and library types. The collection API remains strongly typed while the common iterable/query infrastructure provides polymorphic traversal.

The same templates can also generate collections for your own derived types (see the "Custom types" section below).

### Explicit ownership

The query infrastructure distinguishes between owned sources and explicitly borrowed sources. This allows temporary expressions to safely become query sources without requiring the caller to manage their lifetime manually.

### Familiar semantics

Where the library provides operations corresponding to established LINQ-style collection operations, their behavior follows the established .NET semantics as closely as practical for Fortran.

## Installation

### Requirements

The library requires a modern Fortran compiler supporting the language features used by the implementation.

| Compiler | Minimum version |
|----------|-----------------|
| gfortran | 15.2 |
| Intel ifx | 2024.2 |

gfortran 14 and older miscompile character arrays passed between `class(*)` arguments: queries over native character arrays, such as `["one", "two"] .concat. ["three", "four"]`, return corrupted strings.

The project uses Fortran preprocessing for the generation of the strongly typed collection implementations.

The test suite also uses the project's assertion framework and test utilities.

### Building

#### Get the code

```bash
git clone "https://github.com/davidpfister/collections.f"
cd collections.f
```

#### Build with fpm

The project can be built using `fpm`:

```bash
fpm build
```

Tests can be executed with:

```bash
fpm test
```

The exact compiler configuration depends on the selected Fortran compiler and project configuration.

#### Regenerating the collections

The sources in `src/` (`Deque.f90`, `List.f90`, `Map.f90`, ...) are generated from the templates in `include/` and committed, so a normal build does not need any extra step. After changing a template, regenerate them with:

```powershell
./tools/Update-Collections.ps1                 # all templates
./tools/Update-Collections.ps1 -Name List,Map  # selected templates
```

The script runs `fpp -P -I include` on every `include/*.t90` (into `src/`) and `tests/*.t90` (into `tests/`), then strips the blank lines left behind by the preprocessor. It requires Intel's `fpp` (on `PATH` or passed with `-Fpp`); `cpp` cannot expand the templates.

The `#ifdef _R16` guards are not resolved during generation. The `real128`/`complex128` collections are always generated, and their `#ifdef _R16` guards are kept in `src/`. They are therefore built only when `_R16` is defined at compile time, for example:

```bash
fpm build --flag "-D_R16"
```

Other macros can be kept the same way with `-Preserve`. `-Preserve @()` resolves every conditional at generation time instead.

## Quick Start

### Creating a collection

Collections can be constructed directly from arrays.

```fortran
use collections_list

type(list_int32) :: values

values = list_int32([1, 2, 3, 4, 5])
...
```

Collections can also be used through the common `iterable` abstraction:

```fortran
class(iterable), allocatable :: source

source = list_int32([1, 2, 3, 4, 5])
...
```

### Shorthand declarations with `collections.inc`

The include file `collections.inc` provides macros that let you write the element type as an argument. It also brings in the `collections` and `collections_query` modules:

```fortran
program main
    use collections
    use collections_query
#include "collections.inc"
    implicit none

    type(list(int32)) :: values
    type(hashset(string)) :: names
    type(map(string,int32)) :: ages

    values = list(int32)([1, 2, 3, 4, 5])
    call names%add('Ada')
    call ages%add('Ada', 36)
end program
...
```

| Shorthand     | Expands to    |
|---------------|---------------|
| `list(T)`     | `list_T`      |
| `deque(T)`    | `deque_T`     |
| `queue(T)`    | `queue_T`     |
| `stack(T)`    | `stack_T`     |
| `hashset(T)`  | `set_T`       |
| `map(K,V)`    | `map_K_V`     |

A few rules apply:

- Include the file where `use` statements are allowed, before `implicit none`, and compile with preprocessing enabled (`-cpp` for gfortran, `-fpp` for ifx).
- Do not put spaces inside the parentheses: write `map(string,int32)`, not `map(string, int32)`. gfortran keeps the space, which splits the generated type name.
- The macro names are lowercase and case-sensitive, and they replace every matching name followed by `(`. The set shorthand is called `hashset` so that it does not capture the `set` method of lists (`call values%set(2, 25)`).
- The two explicit `use` statements are redundant for the compiler, but `fpm` does not look for dependencies inside included files and needs them to build the modules. Other build systems can omit them if the library is already built.

### Iterating over a collection

An iterable provides an iterator:

```fortran
class(iterator), allocatable :: it

it = source%get_iterator()

do while (it%move_next())
    select type (value => it%current)
    type is (integer(int32))
        print *, value
    end select
end do
...
```

The iterator can be reset and traversed again:

```fortran
call it%reset()
...
```

### Filtering

The `where` query selects elements satisfying a predicate:

```fortran
query = (source) .where. (predicate(is_even))
...
```

### Transforming

The `select` query transforms every element:

```fortran
query = (source) .select. (selector(square_integer))
...
```

Queries can be chained:

```fortran
query = (source) &
      .where.  (predicate(is_even)) &
      .select. (selector(square_integer))
...
```

### Taking and skipping elements

The `skip` and `take` operations control the number of elements processed:

```fortran
query = (source) .skip. 2
query = (query) .take. 5
...
```

The corresponding conditional operations are `skipwhile` and `takewhile`:

```fortran
query = (source) .skipwhile. (predicate(is_negative))
query = (query) .takewhile. (predicate(is_less_than_100))
...
```

### Removing duplicates

`distinct` removes duplicate values:

```fortran
query = .distinct. (source)
...
```

The result contains the first occurrence of each distinct value according to the collection's equality semantics.

### Reversing

`reverse` enumerates the source in reverse order:

```fortran
query = .reverse. (source)
...
```

### Concatenating collections

Two iterables can be concatenated:

```fortran
query = (first) .concat. (second)
...
```

The resulting iterable enumerates all elements of the first source followed by all elements of the second source.

### Combining two sequences

`zip` combines two sequences element by element. The result is a sequence of tuples containing the corresponding elements from each source. The operation stops when either source is exhausted.

```fortran
query = .zip. tuple(first, second)
...
```

For example, if `first` contains `[1, 2, 3]` and `second` contains `[10, 20, 30]`, the resulting sequence contains:

```text
(1, 10)
(2, 20)
(3, 30)
```

The result can also be transformed by supplying a `zip_selector`. The selector receives each pair and produces the corresponding result value:

```fortran
query = (tuple(first, second)) .zip. (zip_selector(add_values))
...
```

For example, with `add_values`, the preceding query produces:

```text
11
22
33
```

The two sources can be arrays, iterables, or a combination of the two:

```fortran
query = .zip. tuple(first_array, second_iterable)
...
```

An empty source produces an empty result, and when the sources have different lengths, only the pairs for which both sources contain an element are produced.

`zip` preserves the order of both input sequences. The resulting iterable can be enumerated multiple times, and its iterators can be reset independently.

### Terminal operations

Terminal operations consume the iterable and return a final result.

For example:

```fortran
n = query%count()
...
```

```fortran
total = query%sum()
...
```

```fortran
minimum = query%min()
maximum = query%max()
...
```

Predicates can also be applied directly:

```fortran
has_even = query%any(predicate(is_even))
all_even = query%all(predicate(is_even))
none_odd = query%none(predicate(is_odd))
...
```

For a single-element query:

```fortran
value = query%single()
...
```

The `_or_default` variants are useful when an empty sequence is a valid result:

```fortran
value = query%first_or_default()
...
```

### Materializing a query

A query is an `iterable`, so it can be used to construct a concrete collection.

For example:

```fortran
class(iterable), allocatable :: query
type(list_int32) :: result

query = ([1, 2, 3, 4, 5]) .where. (predicate(is_even))

result = list_int32(query)
...
```

The same approach can be used with the other concrete collections:

```fortran
result = deque_int32(query)
result = queue_int32(query)
result = stack_int32(query)
result = set_int32(query)
...
```

This provides a natural boundary between query processing and materialized storage.

## Collections

### List

`list` provides ordered, dynamically sized storage.

Elements retain their insertion order and can be enumerated through the common `iterable` interface.

### Deque

`deque` provides double-ended collection semantics and supports insertion and removal at both ends.

It is also an iterable and can therefore be used directly as a query source.

### Queue

`queue` provides FIFO semantics.

Its enumeration order follows the logical queue order, allowing queues to participate directly in query pipelines.

### Stack

`stack` provides LIFO semantics.

Enumeration follows the stack's observable order, so a stack can be passed to a query without first materializing it into another collection.

### Set

`set` stores unique values according to the collection's equality semantics.

It is also an iterable and can therefore be filtered, transformed, combined, or reduced using the query infrastructure.

### Map

`map` associates keys with values.

Maps can be accessed through key-based operations such as insertion, lookup, removal, and membership testing. A map is also iterable, with its elements represented by key/value pairs.

Maps can therefore participate in query pipelines in the same way as the other collections.

### Tuples

The library provides tuples for grouping multiple values into a single object.

Tuples support multiple arities and can be used to represent compound values such as the pairs produced when working with maps or zip operations.

Values can be accessed by index, either as a copy or through the tuple's reference-oriented access API.

### Custom types

Every collection is generated from a preprocessor template in `include/`: `list.inc`, `deque.inc`, `queue.inc`, `stack.inc`, `set.inc` and `map.inc`. The built-in instantiations (`list_int32`, `map_string_object`, ...) are produced this way, and you can instantiate the same templates for your own derived types.

Define `T` as the name of your type, and optionally the module it comes from, then include the template:

```fortran
#define T point
#define LIST_MODULE_TYPE point_m
#include "list.inc"
#undef LIST_MODULE_TYPE
#undef T
...
```

This generates the module `collections_list_point`, containing the type `list_point`, with the same API as the built-in lists:

```fortran
use point_m, only: point
use collections_list_point, only: list_point

type(list_point) :: points

call points%add(point(1, 2))
if (points%contains(point(1, 2))) print *, 'found'
...
```

The optional module macro adds `use <module>, only: <type>` to the generated module. There is one per template:

| Template    | Type parameter(s) | Module macro(s)                                  | Generated type |
|-------------|-------------------|--------------------------------------------------|----------------|
| `list.inc`  | `T`               | `LIST_MODULE_TYPE`                               | `list_<T>`     |
| `deque.inc` | `T`               | `DEQUE_MODULE_TYPE`                              | `deque_<T>`    |
| `queue.inc` | `T`               | `QUEUE_MODULE_TYPE`                              | `queue_<T>`    |
| `stack.inc` | `T`               | `STACK_MODULE_TYPE`                              | `stack_<T>`    |
| `set.inc`   | `T`               | `SET_MODULE_TYPE`                                | `set_<T>`      |
| `map.inc`   | `K`, `V`          | `MAP_KEY_MODULE_TYPE`, `MAP_VALUE_MODULE_TYPE`   | `map_<K>_<V>`  |

Map keys and values can each be a custom type or a built-in type token (`int32`, `string`, `object`, ...):

```fortran
#define K string
#define V point
#define MAP_VALUE_MODULE_TYPE point_m
#include "map.inc"
#undef MAP_VALUE_MODULE_TYPE
#undef V
#undef K
...
```

Any name that is not a built-in type token is treated as a derived type. Requirements:

- Elements are stored **by value** (`type(T)`), so the type must support intrinsic or defined assignment.
- **Equality** is needed by `list` (`contains`, `remove`), `set`, and map keys. It uses `==`, so the type must provide a *type-bound* `operator(==)`, either declared directly or inherited from `equatable`. An `operator(==)` interface declared at module level is not imported, because only the type itself is `use`d.
- **Hashing** is needed by `set` and map keys. A type extending `object` is hashed with its `get_hash()`. Any other type is hashed from its raw storage bytes, which is only correct when equal values have identical bytes. In particular, types with allocatable or pointer components should extend `object` and implement `get_hash()`.
- `deque`, `queue` and `stack` need neither equality nor hashing.

The templates must be processed with `fpp`, not `cpp`, because they rely on recursive macro expansion (see [gotchas](.dox/articles/gotchas.md)). Like the library sources in `src/`, generate a plain `.f90` file once and add it to your build:

```bash
fpp -P -I<path-to-collections>/include my_collections.t90 my_collections.f90
```

Inside this repository, any `tests/*.t90` file is also regenerated by `tools/Update-Collections.ps1`.

A complete example covering every template is in [tests/custom_types.t90](tests/custom_types.t90), exercised by [tests/test_custom_types.f90](tests/test_custom_types.f90).

<!-- CONTRIBUTING -->
## Contributing

Contributions are what make the open source community such an amazing place to learn, inspire, and create. Any contributions you make are **greatly appreciated**. So, thank you for considering contributing to _collections.f_.
Please review and follow these [guidelines](https://github.com/davidpfister/collections.f/tree/master?tab=contributing-ov-file) to make the contribution process simple and effective for all involved. In return, the developers will help address your problem, evaluate changes, and guide you through your pull requests.

By contributing to _collections.f_, you certify that you own or are allowed to share the content of your contribution under the same license.

<!-- LICENSE -->
## License

Distributed under the MIT License.

[![Contributors][contributors-shield]][contributors-url]
[![Forks][forks-shield]][forks-url]
[![Stargazers][stars-shield]][stars-url]
[![Issues][issues-shield]][issues-url]
[![MIT License][license-shield]][license-url]

<!-- MARKDOWN LINKS & IMAGES -->
[contributors-shield]: https://img.shields.io/github/contributors/davidpfister/collections.f.svg
[contributors-url]: https://github.com/davidpfister/collections.f/graphs/contributors
[forks-shield]: https://img.shields.io/github/forks/davidpfister/collections.f.svg
[forks-url]: https://github.com/davidpfister/collections.f/network/members
[stars-shield]: https://img.shields.io/github/stars/davidpfister/collections.f.svg
[stars-url]: https://github.com/davidpfister/collections.f/stargazers
[issues-shield]: https://img.shields.io/github/issues/davidpfister/collections.f.svg
[issues-url]: https://github.com/davidpfister/collections.f/issues
[license-shield]: https://img.shields.io/github/license/davidpfister/collections.f.svg
[license-url]: https://github.com/davidpfister/collections.f/master/LICENSE
[gfortran]: https://img.shields.io/badge/gfortran-000000&logo=gnu&logoColor=white
[gfortran-url]: https://gcc.gnu.org/wiki/GFortran
[ifort]: https://img.shields.io/badge/ifort-000000&logo=Intel&logoColor=61DAFB
[ifort-url]: https://www.intel.com/content/www/us/en/developer/tools/oneapi/fortran-compiler.html
[fpm]: https://img.shields.io/badge/fpm-000000&logo=Fortran&logoColor=734F96
[fpm-url]: https://fpm.fortran-lang.org/
[Iconjam]: https://www.flaticon.com/free-icons/container
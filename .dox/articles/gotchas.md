# Known Compiler Issues {#issues}

During the development and testing of the library, several compiler-specific issues were encountered. These are not limitations of the library's API, but compiler bugs or parsing limitations that can affect otherwise valid standard Fortran code.

## Intel Fortran: dotted-string parsing and defined operators

Intel `ifort` and `ifx` can incorrectly parse expressions involving defined (user-defined) operators when the operands are not enclosed in parentheses.

This is particularly relevant to this library because the query API makes extensive use of defined operators such as:

```fortran
query = numbers .where. (predicate(is_even))
...
```

and:

```fortran
query = numbers .skip. 2
...
```

The Intel compiler can interpret the dotted operator syntax incorrectly, producing an error referring to a "dotted string" or even treating the expression as if it involved a structure component.

This issue is documented in the Intel Fortran Community:

[Intel Community — Incorrect error message about a "dotted string"](https://community.intel.com/t5/Intel-Fortran-Compiler/Incorrect-error-message-about-a-quot-dotted-string-quot/m-p/1738423/highlight/true?utm_source=chatgpt.com)

The workaround is to explicitly parenthesize the left-hand and/or right-hand operand of the defined operator:

```fortran
query = (numbers) .where. (predicate(is_even))
...
```

For binary operators, the same approach can be used on both operands when necessary:

```fortran
query = (first) .concat. (second)
...
```

This is a compiler parsing issue; the defined-operator syntax itself is standard Fortran.

## gfortran: segmentation fault with arrays of strings and polymorphic allocation

gfortran has a known bug affecting sourced allocation of polymorphic arrays when the source is a character array.

The problem is particularly relevant to this library because its generic collection implementation uses polymorphic allocatable components for types such as strings and `class(*)`.

A minimal reproducer is:

```fortran
type :: any_vector
    class(*), allocatable :: x(:)
end type

type(any_vector) :: a

allocate(a%x(2), source=['foo','bar'])
...
```

With affected versions of gfortran, this program compiles successfully but terminates with a segmentation fault at runtime. The GCC bug report shows the failure occurring in the generated character-copy routine.

This is tracked by GCC as PR 67564:

[GCC PR 67564 — Segfault on sourced allocation statement with class(*) arrays](https://gcc.gnu.org/bugzilla/show_bug.cgi?id=67564)

A related issue is GCC PR 98141, which concerns sourced allocation from an empty string or zero-length character array to an unlimited-polymorphic allocatable:

[GCC PR 98141 — Segmentation fault with empty string sourced allocation](https://gcc.gnu.org/bugzilla/show_bug.cgi?id=98141)

These are compiler issues rather than restrictions imposed by the Fortran language or by the library API.

When this problem is encountered, the practical workaround is to avoid the affected polymorphic sourced-allocation path for character arrays. The library consequently takes care to avoid relying on this compiler behavior in its string-related implementations.

## gfortran: `associated` can cause an internal compiler error for procedure components

gfortran can produce an internal compiler error (ICE) when the intrinsic `associated` is applied to a procedure component.

The library uses procedure components in several of its callable wrappers, including predicates, selectors, reducers, and similar types. A typical example is checking whether a procedure component has been associated:

```fortran
if (associated(this%apply)) then
    ...
end if
...
```

With some gfortran versions, this can result in an internal compiler error rather than a normal compilation diagnostic.

The workaround is to obtain the C function address and use `c_associated` instead:

```fortran
use, intrinsic :: iso_c_binding, only : c_associated, c_funloc

if (c_associated(c_funloc(this%apply))) then
    ...
end if
...
```

This workaround is used because `c_funloc` provides the address of the procedure and `c_associated` can test that address without triggering the gfortran compiler issue.

## cpp: incomplete recursive macro expansion in the collection generators

The collection types are generated from preprocessor templates. The generator relies on multiple levels of macro expansion, including expansion of a macro produced by token concatenation.

For example, the generator contains definitions of the form:

```c
#define LIST_IS_OBJECT(T) MACRO_CAT2(LIST_IS_OBJECT_,T)
```

with type-specific macros such as:

```c
#define LIST_IS_OBJECT_int8 0
```

When `T` is `int8`, the expected expansion is:

```text
LIST_IS_OBJECT(int8)
        ↓
MACRO_CAT2(LIST_IS_OBJECT_, int8)
        ↓
LIST_IS_OBJECT_int8
        ↓
0
```

The C preprocessor (`cpp`) performs the token concatenation and produces:

```text
LIST_IS_OBJECT_int8
```

but does not perform the additional expansion required to turn that newly generated macro name into `0`.

The collection generators therefore do not preprocess correctly with `cpp`.

The same generator works correctly with `fpp`, which performs the additional macro expansion pass required by the templates.

This is a limitation of using `cpp` as the Fortran preprocessor rather than an issue with the generated Fortran code itself. The collection generator currently requires a preprocessor with the recursive macro-expansion behavior provided by `fpp`.

```
cd src
fpp -P -I../include List.t90 List.f90
```

## Summary

The known compiler-specific issues are:

| Compiler | Issue | Workaround |
|---|---|---|
| Intel `ifort` / `ifx` | Incorrect parsing of dotted strings / defined operators | Parenthesize operands of defined operators |
| gfortran | Segmentation fault involving arrays of strings | Avoid affected compiler versions or code paths |
| gfortran | ICE with `associated` on procedure components | Use `c_associated(c_funloc(...))` |

These workarounds are implementation details required for compiler compatibility. They do not change the intended API of the library.
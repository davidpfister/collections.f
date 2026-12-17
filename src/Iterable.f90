!> @file
!! @defgroup group_iterable Iterable sequences
!! Provides the abstract iterable sequence abstraction and its terminal operations.
!!
!! The module defines `iterable`, the common contract implemented by every
!! concrete collection and query sequence. A concrete type only implements
!! `get_iterator`; every other operation is provided by `iterable` on top of
!! that single procedure. Algorithms that accept a `class(iterable)` argument
!! therefore work unchanged with lists, sets, maps, arrays wrapped with
!! `array`, and lazily evaluated queries.
!!
!! Terminal operations traverse the sequence with their own iterator and
!! return a result. They do not modify the iterable, and each call traverses
!! the sequence again; for a query, this re-evaluates the query.
!!
!! Features:
!! - abstract iterator-based traversal;
!! - sequence equality, string conversion, and hashing;
!! - cardinality and membership tests (`count`, `is_empty`, `includes`);
!! - quantifiers (`any`, `all`, `none`) with a predicate or a plain function;
!! - element selection (`first`, `last`, `single`) and their `_or_default`
!!   forms;
!! - numeric aggregation (`sum`, `product`, `average`) and ordered
!!   minimum/maximum (`min`, `max`);
!! - left-to-right folding with `reduce`.
!!
!! Conventions shared by the operations:
!! - `first`, `last` and `single` return an allocated copy of the element and
!!   stop execution with an error when no suitable element exists.
!! - The `_or_default` forms are subroutines taking the result as an
!!   `inout` argument. The caller stores a default value in it beforehand;
!!   it is replaced only when a suitable element exists.
!! - `sum`, `product`, `min` and `max` are subroutines whose result argument
!!   selects the arithmetic: its dynamic type must match the element type
!!   exactly. On an empty sequence the argument is left unchanged.
!! - Predicates can be passed either as a `predicate` wrapper or directly as
!!   a function conforming to `function_predicate`.
!!
!! @section iterable_examples Examples
!!
!! Cardinality and membership:
!!
!! @code{.f90}
!! type(list_int32) :: values
!!
!! values = list_int32([1, 2, 3, 4])
!! print *, values%count()          ! 4
!! print *, values%includes(3)      ! T
!! print *, values%is_empty()       ! F
!! ...
!! @endcode
!!
!! Quantifiers and element selection:
!!
!! @code{.f90}
!! class(*), allocatable :: x
!!
!! if (values%any(is_even)) print *, 'contains an even value'
!! if (values%all(predicate(is_positive))) print *, 'all positive'
!! x = values%first()
!! ...
!! @endcode
!!
!! Aggregation; the type of the result argument selects the arithmetic:
!!
!! @code{.f90}
!! integer(int32) :: total
!! real(real64) :: mean
!!
!! total = 0
!! call values%sum(total)           ! 10
!! call values%average(mean)        ! 2.5
!! ...
!! @endcode
!!
!! Providing a default for an empty result:
!!
!! @code{.f90}
!! class(*), allocatable :: x
!!
!! x = -1                           ! default
!! call values%last_or_default(x)   ! 4, or -1 if values is empty
!! ...
!! @endcode
!!
!! Folding a sequence with a custom operation:
!!
!! @code{.f90}
!! class(*), allocatable :: longest
!!
!! call words%reduce(reducer(keep_longest), longest)
!! ...
!! @endcode
module collections_iterable
    use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, r4 => real32, r8 => real64, r16 => &
            real128
    use collections_iterator, only : iterator
    use collections_equatable, only: equatable, operator(.equals.)
    use collections_object, only : object, fnv1a, to_bytes, tostring, hash
    use collections_common, only: predicate, function_predicate, reducer, function_reducer

    implicit none; private

    integer(i8), parameter :: FNV_OFFSET = int(z'CBF29CE484222325', i8)
    integer(i8), parameter :: FNV_PRIME = int(z'100000001B3', i8)

    public :: predicate, reducer

    !> Abstract sequence implemented by concrete collections and queries.
    !!
    !! An `iterable` represents a sequence of elements that can be traversed any
    !! number of times. Concrete types implement the single deferred procedure
    !! `get_iterator`; all other operations are inherited and expressed in terms of
    !! it.
    !!
    !! `iterable` extends `object`, so every sequence also provides:
    !! - `equals`: element-wise comparison with another iterable;
    !! - `to_string`: a representation such as `(1, 2, 3)`;
    !! - `get_hash`: a hash computed from the element hashes, in order.
    !!
    !! Two iterables are equal when they produce the same number of elements and
    !! the corresponding elements are equal according to `.equals.`. The concrete
    !! types do not matter, so a list and a query producing the same elements are
    !! equal.
    !!
    !! @section iterable_type_examples Examples
    !!
    !! Any collection or query can be passed where an iterable is expected:
    !!
    !! @code{.f90}
    !! subroutine report(source)
    !!     class(iterable), intent(in) :: source
    !!
    !!     print *, source%to_string(), source%count()
    !! end subroutine
    !! ...
    !! call report(list_int32([1, 2, 3]))
    !! call report(([1, 2, 3, 4]) .where. predicate(is_even))
    !! ...
    !! @endcode
    !!
    !! A new sequence type only needs an iterator:
    !!
    !! @code{.f90}
    !! type, extends(iterable) :: countdown
    !!     integer :: start = 0
    !! contains
    !!     procedure :: get_iterator => countdown_get_iterator
    !! end type
    !! ...
    !! @endcode
    !!
    !! @ingroup group_iterable
    type, abstract, extends(object), public :: iterable
    contains
        procedure(get_iterator_x), deferred, public :: get_iterator
        procedure, pass(lhs), public                :: equals => iterable_equals
        procedure, pass(this), public               :: to_string => iterable_to_string
        procedure, pass(this), public               :: get_hash => iterable_get_hash
        procedure, pass(this), public               :: count => iterable_count
        procedure, pass(this), public               :: is_empty => iterable_is_empty
        procedure, pass(this), public               :: includes => iterable_includes
        procedure, pass(this), private              :: iterable_any_no_predicate
        procedure, pass(this), private              :: iterable_any_predicate
        procedure, pass(this), private              :: iterable_any_function_predicate
        generic, public :: any => iterable_any_no_predicate, iterable_any_predicate, iterable_any_function_predicate
        procedure, pass(this), private              :: iterable_all_predicate
        procedure, pass(this), private              :: iterable_all_function_predicate
        generic, public :: all => iterable_all_predicate, iterable_all_function_predicate
        procedure, pass(this), private              :: iterable_none_predicate
        procedure, pass(this), private              :: iterable_none_function_predicate
        generic, public :: none => iterable_none_predicate, iterable_none_function_predicate
        procedure, pass(this), public               :: first => iterable_first
        procedure, pass(this), public               :: last => iterable_last
        procedure, pass(this), private              :: iterable_single
        procedure, pass(this), private              :: iterable_single_predicate
        procedure, pass(this), private              :: iterable_single_function_predicate
        generic, public :: single => iterable_single, iterable_single_predicate, iterable_single_function_predicate
        procedure, pass(this), public               :: first_or_default => iterable_first_or_default
        procedure, pass(this), public               :: last_or_default => iterable_last_or_default
        procedure, pass(this), private              :: iterable_single_or_default
        procedure, pass(this), private              :: iterable_single_or_default_predicate
        procedure, pass(this), private              :: iterable_single_or_default_function_predicate
        generic, public :: single_or_default => iterable_single_or_default, iterable_single_or_default_predicate, &
                iterable_single_or_default_function_predicate
        procedure, pass(this), public               :: sum => iterable_sum
        procedure, pass(this), public               :: product => iterable_product
        procedure, pass(this), public               :: min => iterable_min
        procedure, pass(this), public               :: max => iterable_max
        procedure, pass(this), public               :: average => iterable_average
        procedure, pass(this), private              :: iterable_reduce_reducer
        procedure, pass(this), private              :: iterable_reduce_function_reducer
        generic, public :: reduce => iterable_reduce_reducer, iterable_reduce_function_reducer
    end type

    !> Creates an iterator over the sequence.
    !!
    !! This is the only procedure a concrete iterable implements. Each call returns a
    !! new, independent iterator positioned before the first element, so several
    !! traversals can proceed at the same time. All terminal operations of
    !! `iterable` are built on it.
    !!
    !! The `target` attribute on `this` allows the returned iterator to keep a
    !! pointer to the sequence it traverses. The sequence must therefore remain
    !! alive and unmodified while the iterator is in use.
    !!
    !! @param[in] this
    !! Sequence to traverse.
    !!
    !! @return A new iterator positioned before the first element.
    !!
    !! @ingroup group_iterable
    abstract interface
        function get_iterator_x(this) result(it)
            import
            implicit none
            class(iterable), target, intent(in) :: this
            class(iterator), allocatable :: it
        end function
    end interface

contains

    !> Compares the sequence with another iterable, element by element.
    !!
    !! The sequences are equal when they have the same length and every pair of
    !! corresponding elements is equal according to `.equals.`. The concrete types
    !! of the two iterables are not compared. A right-hand operand that is not an
    !! iterable is never equal.
    !!
    !! @param[in] lhs
    !! Sequence on the left-hand side.
    !! @param[in] rhs
    !! Value on the right-hand side.
    !!
    !! @return `.true.` when both sequences contain equal elements in the same
    !! order; `.false.` otherwise.
    !!
    !! @ingroup group_iterable
    logical function iterable_equals(lhs, rhs) result(res)
        class(iterable), intent(in)     :: lhs
        class(equatable), intent(in)    :: rhs
        !private
        integer :: i
        class(iterator), allocatable :: it1, it2

        select type (rhs)
        class is (iterable)
            res = .true.
            it1 = lhs%get_iterator()
            it2 = rhs%get_iterator()
            do while (it1%move_next())
                if (it2%move_next()) then
                    res = it1%current .equals. it2%current
                    if (.not. res) exit
                else
                    res = .false.
                    exit
                end if
            end do
            if (res .and. it2%move_next()) then
                res = .false.
            end if
        class default
            res = .false.
        end select
    end function

    !> Converts the sequence to a string.
    !!
    !! Each element is converted with `tostring`, and the results are separated by
    !! `, ` and enclosed in parentheses, for example `(1, 2, 3)`. An empty sequence
    !! produces `()`.
    !!
    !! @param[in] this
    !! Sequence to convert.
    !!
    !! @return The textual representation of the sequence.
    !!
    !! @ingroup group_iterable
    function iterable_to_string(this) result(str)
        class(iterable), intent(in)     :: this
        character(:), allocatable :: str
        !private
        class(iterator), allocatable :: it
        integer :: i

        str = '('
        it = this%get_iterator()
        i = 0
        do while (it%move_next())
            i = i + 1
            if (i > 1) str = str // ', '
            str = str // tostring(it%current)
        end do

        str = str // ')'
    end function

    !> Computes a hash value from the elements of the sequence.
    !!
    !! The element hashes, obtained with `hash`, are combined in sequence order
    !! with the FNV-1a scheme. Equal sequences therefore produce equal hashes, and
    !! the order of the elements is significant.
    !!
    !! @param[in] this
    !! Sequence to hash.
    !!
    !! @return The 64-bit hash of the sequence.
    !!
    !! @ingroup group_iterable
    function iterable_get_hash(this) result(res)
        class(iterable), intent(in) :: this
        integer(i8) :: res
        !private
        class(iterator), allocatable :: it

        res = FNV_OFFSET
        it = this%get_iterator()
        do while (it%move_next())
            res = ieor(res, hash(it%current))
            res = res * FNV_PRIME
        end do
    end function

    !> Returns the number of elements in the sequence.
    !!
    !! The whole sequence is traversed. For a query, every element is evaluated.
    !!
    !! @param[in] this
    !! Sequence to count.
    !!
    !! @return The number of elements.
    !!
    !! @ingroup group_iterable
    integer function iterable_count(this) result(res)
        class(iterable), intent(in) :: this
        !private
        class(iterator), allocatable :: it

        res = 0
        it = this%get_iterator()
        do while (it%move_next())
            res = res + 1
        end do
    end function

    !> Determines whether the sequence contains no elements.
    !!
    !! Only the first element is requested, so the operation is inexpensive even
    !! for long sequences and queries.
    !!
    !! @param[in] this
    !! Sequence to inspect.
    !!
    !! @return `.true.` if the sequence has no elements; `.false.` otherwise.
    !!
    !! @ingroup group_iterable
    logical function iterable_is_empty(this) result(res)
        class(iterable), intent(in) :: this
        !private
        class(iterator), allocatable :: it

        res = .false.
        it = this%get_iterator()
        res = .not. it%move_next()
    end function

    !> Determines whether the sequence contains a value.
    !!
    !! Elements are compared with `value` using `.equals.`, so the element and the
    !! value must have the same dynamic type to be equal. The traversal stops at
    !! the first match.
    !!
    !! @param[in] this
    !! Sequence to search.
    !! @param[in] value
    !! Value to look for.
    !!
    !! @return `.true.` if an element equal to `value` exists; `.false.`
    !! otherwise.
    !!
    !! @ingroup group_iterable
    logical function iterable_includes(this, value) result(res)
        class(iterable), intent(in) :: this
        class(*), intent(in)        :: value
        !private
        class(iterator), allocatable :: it

        res = .false.
        it = this%get_iterator()
        do while (it%move_next())
            res = it%current .equals. value
            if (res) return
        end do
    end function

    !> Determines whether the sequence contains at least one element.
    !!
    !! This is the `any()` form without a predicate; it is equivalent to
    !! `.not. is_empty()`.
    !!
    !! @param[in] this
    !! Sequence to inspect.
    !!
    !! @return `.true.` if the sequence has at least one element.
    !!
    !! @ingroup group_iterable
    logical function iterable_any_no_predicate(this) result(res)
        class(iterable), intent(in) :: this
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()
        res = it%move_next()
    end function

    !> Determines whether at least one element satisfies a predicate.
    !!
    !! The traversal stops at the first element that satisfies the predicate. An
    !! empty sequence returns `.false.`. Execution stops with an error if the
    !! predicate is not associated with a procedure.
    !!
    !! @param[in] this
    !! Sequence to test.
    !! @param[in] p
    !! Predicate applied to the elements.
    !!
    !! @return `.true.` if an element satisfies `p`; `.false.` otherwise.
    !!
    !! @ingroup group_iterable
    logical function iterable_any_predicate(this, p) result(res)
        class(iterable), intent(in) :: this
        type(predicate), intent(in) :: p
        !private
        class(iterator), allocatable :: it

        if (.not. p%associated()) then
            error stop 'iterable%any: predicate is not associated'
        end if

        res = .false.
        it = this%get_iterator()

        do while (it%move_next())
            if (p%apply(it%current)) then
                res = .true.
                return
            end if
        end do
    end function

    !> Determines whether at least one element satisfies a predicate function.
    !!
    !! Same as the `predicate` form, with the function passed directly.
    !!
    !! @param[in] this
    !! Sequence to test.
    !! @param[in] f
    !! Function conforming to `function_predicate`.
    !!
    !! @return `.true.` if an element satisfies `f`; `.false.` otherwise.
    !!
    !! @ingroup group_iterable
    logical function iterable_any_function_predicate(this, f) result(res)
        class(iterable), intent(in)     :: this
        procedure(function_predicate)   :: f
        !private
        class(iterator), allocatable :: it

        res = .false.
        it = this%get_iterator()

        do while (it%move_next())
            if (f(it%current)) then
                res = .true.
                return
            end if
        end do
    end function

    !> Determines whether every element satisfies a predicate.
    !!
    !! The traversal stops at the first element that does not satisfy the
    !! predicate. An empty sequence returns `.true.`. Execution stops with an error
    !! if the predicate is not associated with a procedure.
    !!
    !! @param[in] this
    !! Sequence to test.
    !! @param[in] p
    !! Predicate applied to the elements.
    !!
    !! @return `.true.` if no element fails `p`; `.false.` otherwise.
    !!
    !! @ingroup group_iterable
    logical function iterable_all_predicate(this, p) result(res)
        class(iterable), intent(in) :: this
        type(predicate), intent(in) :: p
        !private
        class(iterator), allocatable :: it

        if (.not. associated(p%apply)) then
            error stop 'iterable%all: predicate is not associated'
        end if

        res = .true.
        it = this%get_iterator()

        do while (it%move_next())
            if (.not. p%apply(it%current)) then
                res = .false.
                return
            end if
        end do
    end function

    !> Determines whether every element satisfies a predicate function.
    !!
    !! Same as the `predicate` form, with the function passed directly.
    !!
    !! @param[in] this
    !! Sequence to test.
    !! @param[in] f
    !! Function conforming to `function_predicate`.
    !!
    !! @return `.true.` if no element fails `f`; `.false.` otherwise.
    !!
    !! @ingroup group_iterable
    logical function iterable_all_function_predicate(this, f) result(res)
        class(iterable), intent(in)     :: this
        procedure(function_predicate)   :: f
        !private
        class(iterator), allocatable :: it

        res = .true.
        it = this%get_iterator()

        do while (it%move_next())
            if (.not. f(it%current)) then
                res = .false.
                return
            end if
        end do
    end function

    !> Determines whether no element satisfies a predicate.
    !!
    !! The traversal stops at the first element that satisfies the predicate. An
    !! empty sequence returns `.true.`. Execution stops with an error if the
    !! predicate is not associated with a procedure.
    !!
    !! @param[in] this
    !! Sequence to test.
    !! @param[in] p
    !! Predicate applied to the elements.
    !!
    !! @return `.true.` if no element satisfies `p`; `.false.` otherwise.
    !!
    !! @ingroup group_iterable
    logical function iterable_none_predicate(this, p) result(res)
        class(iterable), intent(in) :: this
        type(predicate), intent(in) :: p
        !private
        class(iterator), allocatable :: it

        if (.not. associated(p%apply)) then
            error stop 'iterable%none: predicate is not associated'
        end if

        res = .true.
        it = this%get_iterator()

        do while (it%move_next())
            if (p%apply(it%current)) then
                res = .false.
                return
            end if
        end do
    end function

    !> Determines whether no element satisfies a predicate function.
    !!
    !! Same as the `predicate` form, with the function passed directly.
    !!
    !! @param[in] this
    !! Sequence to test.
    !! @param[in] f
    !! Function conforming to `function_predicate`.
    !!
    !! @return `.true.` if no element satisfies `f`; `.false.` otherwise.
    !!
    !! @ingroup group_iterable
    logical function iterable_none_function_predicate(this, f) result(res)
        class(iterable), intent(in)     :: this
        procedure(function_predicate)   :: f
        !private
        class(iterator), allocatable :: it

        res = .true.
        it = this%get_iterator()

        do while (it%move_next())
            if (f(it%current)) then
                res = .false.
                return
            end if
        end do
    end function

    !> Returns the first element of the sequence.
    !!
    !! Execution stops with an error if the sequence is empty. Use
    !! `first_or_default` when an empty sequence is an expected case.
    !!
    !! @param[in] this
    !! Sequence to read.
    !!
    !! @return An allocated copy of the first element.
    !!
    !! @ingroup group_iterable
    function iterable_first(this) result(value)
        class(iterable), intent(in) :: this
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        if (.not. it%move_next()) then
            error stop 'iterable%first: sequence contains no elements'
        end if

        allocate(value, source=it%current)
    end function

    !> Returns the last element of the sequence.
    !!
    !! The sequence is traversed twice: once to count the elements and once to
    !! reach the last one. Execution stops with an error if the sequence is empty.
    !!
    !! @param[in] this
    !! Sequence to read.
    !!
    !! @return An allocated copy of the last element.
    !!
    !! @ingroup group_iterable
    function iterable_last(this) result(value)
        class(iterable), intent(in) :: this
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it
        integer :: count, i
        logical :: next

        it = this%get_iterator()
        count = this%count()

        if (count == 0) then
            error stop 'iterable%last: sequence contains no elements'
        end if

        i = 0
        do while (i < count)
            next = it%move_next()
            i = i + 1
        end do
        allocate(value, source=it%current)
    end function

    !> Returns the only element of the sequence.
    !!
    !! Execution stops with an error if the sequence is empty or contains more
    !! than one element. Use it to assert that exactly one element exists.
    !!
    !! @param[in] this
    !! Sequence to read.
    !!
    !! @return An allocated copy of the only element.
    !!
    !! @ingroup group_iterable
    function iterable_single(this) result(value)
        class(iterable), intent(in) :: this
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        if (.not. it%move_next()) then
            error stop 'iterable%single: sequence contains no elements'
        end if

        allocate(value, source=it%current)
        if (it%move_next()) then
            error stop 'iterable%single: sequence contains more than one element'
        end if
    end function

    !> Returns the only element that satisfies a predicate.
    !!
    !! The whole sequence is traversed. Execution stops with an error if more than
    !! one element satisfies the predicate, or if the predicate is not associated
    !! with a procedure. If no element satisfies it, the result is unallocated.
    !!
    !! @param[in] this
    !! Sequence to search.
    !! @param[in] p
    !! Predicate selecting the element.
    !!
    !! @return An allocated copy of the matching element, or an unallocated value
    !! if there is none.
    !!
    !! @ingroup group_iterable
    function iterable_single_predicate(this, p) result(value)
        class(iterable), intent(in) :: this
        type(predicate), intent(in) :: p
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        if (.not. associated(p%apply)) then
            error stop 'iterable%single: predicate is not associated'
        end if

        it = this%get_iterator()
        do while (it%move_next())
            if (p%apply(it%current)) then
                if (allocated(value)) then
                    error stop 'iterable%single: sequence contains more than one element'
                end if
                allocate(value, source=it%current)
            end if
        end do
    end function

    !> Returns the only element that satisfies a predicate function.
    !!
    !! Same as the `predicate` form, with the function passed directly.
    !!
    !! @param[in] this
    !! Sequence to search.
    !! @param[in] f
    !! Function conforming to `function_predicate`.
    !!
    !! @return An allocated copy of the matching element, or an unallocated value
    !! if there is none.
    !!
    !! @ingroup group_iterable
    function iterable_single_function_predicate(this, f) result(value)
        class(iterable), intent(in)     :: this
        procedure(function_predicate)   :: f
        class(*), allocatable :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        do while (it%move_next())
            if (f(it%current)) then
                if (allocated(value)) then
                    error stop 'iterable%single: sequence contains more than one element'
                end if
                allocate(value, source=it%current)
            end if
        end do
    end function

    !> Retrieves the first element, keeping a default for an empty sequence.
    !!
    !! If the sequence has at least one element, `value` is replaced by a copy of
    !! the first one. Otherwise `value` is left unchanged, so it keeps the default
    !! stored in it by the caller (or stays unallocated).
    !!
    !! @param[in] this
    !! Sequence to read.
    !! @param[inout] value
    !! On entry, the default; on exit, the first element if one exists.
    !!
    !! @ingroup group_iterable
    subroutine iterable_first_or_default(this, value)
        class(iterable), intent(in)             :: this
        class(*), allocatable, intent(inout)    :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()
        if (it%move_next()) then
            if (allocated(value)) deallocate(value)
            allocate(value, source=it%current)
        end if
    end subroutine

    !> Retrieves the last element, keeping a default for an empty sequence.
    !!
    !! If the sequence has at least one element, `value` is replaced by a copy of
    !! the last one. Otherwise `value` is left unchanged. The sequence is traversed
    !! twice.
    !!
    !! @param[in] this
    !! Sequence to read.
    !! @param[inout] value
    !! On entry, the default; on exit, the last element if one exists.
    !!
    !! @ingroup group_iterable
    subroutine iterable_last_or_default(this, value)
        class(iterable), intent(in)             :: this
        class(*), allocatable, intent(inout)    :: value
        !private
        class(iterator), allocatable :: it
        integer :: count, i
        logical :: next

        it = this%get_iterator()
        count = this%count()
        if (count == 0) return

        i = 0
        do while (i < count)
            next = it%move_next()
            i = i + 1
        end do
        if (allocated(value)) deallocate(value)
        allocate(value, source=it%current)
    end subroutine

    !> Retrieves the only element, keeping a default for an empty sequence.
    !!
    !! If the sequence has exactly one element, `value` is replaced by a copy of
    !! it. If the sequence is empty, `value` is left unchanged. Execution stops
    !! with an error if the sequence contains more than one element.
    !!
    !! @param[in] this
    !! Sequence to read.
    !! @param[inout] value
    !! On entry, the default; on exit, the only element if there is one.
    !!
    !! @ingroup group_iterable
    subroutine iterable_single_or_default(this, value)
        class(iterable), intent(in)             :: this
        class(*), allocatable, intent(inout)    :: value
        !private
        class(iterator), allocatable :: it

        it = this%get_iterator()

        if (.not. it%move_next()) return

        if (allocated(value)) deallocate(value)
        allocate(value, source=it%current)
        if (it%move_next()) then
            error stop 'iterable%single_or_default: sequence contains more than one element'
        end if
    end subroutine

    !> Retrieves the only element that satisfies a predicate.
    !!
    !! If exactly one element satisfies the predicate, `value` receives a copy of
    !! it. If none does, `value` is left unchanged. Execution stops with an error
    !! if more than one element satisfies the predicate.
    !!
    !! @param[in] this
    !! Sequence to search.
    !! @param[in] p
    !! Predicate selecting the element.
    !! @param[inout] value
    !! On entry, the default; on exit, the matching element if there is one.
    !!
    !! @ingroup group_iterable
    subroutine iterable_single_or_default_predicate(this, p, value)
        class(iterable), intent(in)             :: this
        type(predicate), intent(in)             :: p
        class(*), allocatable, intent(inout)    :: value
        !private
        class(iterator), allocatable :: it
        class(*), allocatable :: match

        it = this%get_iterator()

        do while (it%move_next())
            if (p%apply(it%current)) then
                if (allocated(match)) then
                    error stop 'iterable%single_or_default: sequence contains more than one element'
                end if
                allocate(match, source=it%current)
            end if
        end do

        if (allocated(match)) call move_alloc(match, value)
    end subroutine

    !> Retrieves the only element that satisfies a predicate function.
    !!
    !! Same as the `predicate` form, with the function passed directly.
    !!
    !! @param[in] this
    !! Sequence to search.
    !! @param[in] f
    !! Function conforming to `function_predicate`.
    !! @param[inout] value
    !! On entry, the default; on exit, the matching element if there is one.
    !!
    !! @ingroup group_iterable
    subroutine iterable_single_or_default_function_predicate(this, f, value)
        class(iterable), intent(in)             :: this
        procedure(function_predicate)           :: f
        class(*), allocatable, intent(inout)    :: value
        !private
        class(iterator), allocatable :: it
        class(*), allocatable :: match

        it = this%get_iterator()

        do while (it%move_next())
            if (f(it%current)) then
                if (allocated(match)) then
                    error stop 'iterable%single_or_default: sequence contains more than one element'
                end if
                allocate(match, source=it%current)
            end if
        end do

        if (allocated(match)) call move_alloc(match, value)
    end subroutine

    !> Computes the sum of the elements.
    !!
    !! The dynamic type of `res` selects the arithmetic and must match the element
    !! type exactly. Supported types are the integer, real and complex kinds. The
    !! sum is accumulated in the element type, so integer sums can overflow.
    !!
    !! On an empty sequence `res` is left unchanged, which allows the caller to
    !! provide the value returned in that case (typically zero). Execution stops
    !! with an error if an element does not have the type of `res`, or if that type
    !! is not supported.
    !!
    !! @param[in] this
    !! Sequence of numbers.
    !! @param[inout] res
    !! Result variable; on exit, the sum of the elements.
    !!
    !! @ingroup group_iterable
    subroutine iterable_sum(this, res)
        class(iterable), intent(in) :: this
        class(*), intent(inout)     :: res
        !private
        class(iterator), allocatable :: it
        class(*), allocatable :: current
        integer :: count

        it = this%get_iterator()

        count = 0
        do while (it%move_next())
            count = count + 1
            select type (res)
            type is (integer(i1))
                select type (v => it%current)
                type is (integer(i1))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (integer(i2))
                select type (v => it%current)
                type is (integer(i2))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (integer(i4))
                select type (v => it%current)
                type is (integer(i4))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (integer(i8))
                select type (v => it%current)
                type is (integer(i8))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (real(r4))
                select type (v => it%current)
                type is (real(r4))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (real(r8))
                select type (v => it%current)
                type is (real(r8))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (real(r16))
                select type (v => it%current)
                type is (real(r16))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (complex(r4))
                select type (v => it%current)
                type is (complex(r4))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
            type is (complex(r8))
                select type (v => it%current)
                type is (complex(r8))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
#ifdef _R16
            type is (complex(r16))
                select type (v => it%current)
                type is (complex(r16))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res + v
                class default
                    error stop 'iterable%sum: inconsistent element type'
                end select
#endif
            class default
                error stop 'iterable%sum: unsupported element type'
            end select
        end do
    end subroutine

    !> Computes the product of the elements.
    !!
    !! The dynamic type of `res` selects the arithmetic and must match the element
    !! type exactly. Supported types are the integer, real and complex kinds.
    !!
    !! On an empty sequence `res` is left unchanged, which allows the caller to
    !! provide the value returned in that case (typically one). Execution stops
    !! with an error if an element does not have the type of `res`, or if that type
    !! is not supported.
    !!
    !! @param[in] this
    !! Sequence of numbers.
    !! @param[inout] res
    !! Result variable; on exit, the product of the elements.
    !!
    !! @ingroup group_iterable
    subroutine iterable_product(this, res)
        class(iterable), intent(in) :: this
        class(*), intent(inout)     :: res
        !private
        class(iterator), allocatable :: it
        class(*), allocatable :: current
        integer :: count

        it = this%get_iterator()

        count = 0
        do while (it%move_next())
            count = count + 1
            select type (res)
            type is (integer(i1))
                select type (v => it%current)
                type is (integer(i1))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (integer(i2))
                select type (v => it%current)
                type is (integer(i2))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (integer(i4))
                select type (v => it%current)
                type is (integer(i4))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (integer(i8))
                select type (v => it%current)
                type is (integer(i8))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (real(r4))
                select type (v => it%current)
                type is (real(r4))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (real(r8))
                select type (v => it%current)
                type is (real(r8))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (real(r16))
                select type (v => it%current)
                type is (real(r16))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (complex(r4))
                select type (v => it%current)
                type is (complex(r4))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
            type is (complex(r8))
                select type (v => it%current)
                type is (complex(r8))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
#ifdef _R16
            type is (complex(r16))
                select type (v => it%current)
                type is (complex(r16))
                    if (count == 1) then
                        res = v
                        cycle
                    end if
                    res = res * v
                class default
                    error stop 'iterable%product: inconsistent element type'
                end select
#endif
            class default
                error stop 'iterable%sum: unsupported element type'
            end select
        end do
    end subroutine

    !> Finds the smallest element.
    !!
    !! The dynamic type of `value` selects the comparison and must match the
    !! element type exactly. Supported types are the integer and real kinds, and
    !! character values, which are compared with the intrinsic `<`. Complex values
    !! are not ordered and are not supported. For character values, the result is
    !! stored in `value` with its declared length, so longer elements are truncated
    !! and shorter ones are padded with blanks.
    !!
    !! On an empty sequence `value` is left unchanged. Execution stops with an error
    !! if an element does not have the type of `value`, or if that type is not
    !! supported.
    !!
    !! @param[in] this
    !! Sequence to search.
    !! @param[inout] value
    !! Result variable; on exit, the smallest element.
    !!
    !! @ingroup group_iterable
    subroutine iterable_min(this, value)
        class(iterable), intent(in) :: this
        class(*), intent(inout)     :: value
        !private
        class(iterator), allocatable :: it
        integer :: count

        it = this%get_iterator()

        count = 0
        do while (it%move_next())
            count = count + 1
            select type (value)
            type is (integer(i1))
                select type (v => it%current)
                type is (integer(i1))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i2))
                select type (v => it%current)
                type is (integer(i2))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i4))
                select type (v => it%current)
                type is (integer(i4))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i8))
                select type (v => it%current)
                type is (integer(i8))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r4))
                select type (v => it%current)
                type is (real(r4))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r8))
                select type (v => it%current)
                type is (real(r8))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r16))
                select type (v => it%current)
                type is (real(r16))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (character(*))
                select type (v => it%current)
                type is (character(*))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v < value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            class default
                error stop 'iterable%min: element type is not ordered'
            end select
        end do
    end subroutine

    !> Finds the largest element.
    !!
    !! The dynamic type of `value` selects the comparison and must match the
    !! element type exactly. Supported types are the integer and real kinds, and
    !! character values, which are compared with the intrinsic `>`. Complex values
    !! are not ordered and are not supported. For character values, the result is
    !! stored in `value` with its declared length, so longer elements are truncated
    !! and shorter ones are padded with blanks.
    !!
    !! On an empty sequence `value` is left unchanged. Execution stops with an error
    !! if an element does not have the type of `value`, or if that type is not
    !! supported.
    !!
    !! @param[in] this
    !! Sequence to search.
    !! @param[inout] value
    !! Result variable; on exit, the largest element.
    !!
    !! @ingroup group_iterable
    subroutine iterable_max(this, value)
        class(iterable), intent(in) :: this
        class(*), intent(inout)     :: value
        !private
        class(iterator), allocatable :: it
        integer :: count

        it = this%get_iterator()

        count = 0
        do while (it%move_next())
            count = count + 1
            select type (value)
            type is (integer(i1))
                select type (v => it%current)
                type is (integer(i1))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i2))
                select type (v => it%current)
                type is (integer(i2))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i4))
                select type (v => it%current)
                type is (integer(i4))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (integer(i8))
                select type (v => it%current)
                type is (integer(i8))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r4))
                select type (v => it%current)
                type is (real(r4))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r8))
                select type (v => it%current)
                type is (real(r8))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (real(r16))
                select type (v => it%current)
                type is (real(r16))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            type is (character(*))
                select type (v => it%current)
                type is (character(*))
                    if (count == 1) then
                        value = v
                        cycle
                    end if
                    if (v > value) value = v
                class default
                    error stop 'iterable%min: inconsistent element type'
                end select
            class default
                error stop 'iterable%min: element type is not ordered'
            end select
        end do
    end subroutine

    !> Computes the arithmetic mean of the elements.
    !!
    !! Supported element types are the integer and real kinds; all elements must
    !! have the same type as the first one. The sum is accumulated in `real64`,
    !! so `real128` elements lose precision.
    !!
    !! Execution stops with an error if the sequence is empty, if the elements do
    !! not all have the same type, or if that type is not supported.
    !!
    !! @param[in] this
    !! Sequence of numbers.
    !! @param[inout] value
    !! On exit, the mean of the elements.
    !!
    !! @ingroup group_iterable
    subroutine iterable_average(this, value)
        class(iterable), intent(in) :: this
        real(r8), intent(inout)     :: value
        !private
        class(iterator), allocatable :: it
        integer :: n
        real(r8) :: total

        it = this%get_iterator()
        if (.not. it%move_next()) then
            error stop 'iterable%average: sequence contains no elements'
        end if

        select type (x => it%current)
        type is (integer(i1))
            total = real(x, r8)
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (integer(i1))
                    total = total + real(x, r8)
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        type is (integer(i2))
            total = real(x, r8)
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (integer(i2))
                    total = total + real(x, r8)
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        type is (integer(i4))
            total = real(x, r8)
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (integer(i4))
                    total = total + real(x, r8)
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        type is (integer(i8))
            total = real(x, r8)
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (integer(i8))
                    total = total + real(x, r8)
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        type is (real(r4))
            total = x
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (real(r4))
                    total = total + x
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        type is (real(r8))
            total = x
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (real(r8))
                    total = total + x
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        type is (real(r16))
            total = x
            n = 1
            do while (it%move_next())
                select type (x => it%current)
                type is (real(r16))
                    total = total + x
                class default
                    error stop 'iterable%average: inconsistent element type'
                end select
                n = n + 1
            end do
            value = total / real(n, r8)
        class default
            error stop 'iterable%average: unsupported element type'
        end select
    end subroutine

    !> Combines the elements from left to right with a reducer.
    !!
    !! The first element is used as the initial accumulated value. Each following
    !! element is then combined with it as `acc = r%apply(acc, element)`. For a
    !! sequence `[a, b, c]`, the result is `f(f(a, b), c)`; a single-element
    !! sequence returns that element unchanged.
    !!
    !! Execution stops with an error if the sequence is empty or if the reducer is
    !! not associated with a procedure.
    !!
    !! @param[in] this
    !! Sequence to fold.
    !! @param[in] r
    !! Reducer combining the accumulated value with the next element.
    !! @param[out] value
    !! The final accumulated value.
    !!
    !! @ingroup group_iterable
    subroutine iterable_reduce_reducer(this, r, value)
        class(iterable), intent(in)         :: this
        type(reducer), intent(in)           :: r
        class(*), allocatable, intent(out)  :: value
        !private
        class(iterator), allocatable :: it
        class(*), allocatable :: next

        if (.not. r%associated()) then
            error stop 'iterable%reduce: reducer is not associated'
        end if

        it = this%get_iterator()

        if (.not. it%move_next()) then
            error stop 'iterable%reduce: sequence contains no elements'
        end if

        allocate(value, source=it%current)
        do while (it%move_next())
            next = r%apply(value, it%current)
            call move_alloc(next, value)
        end do
    end subroutine

    !> Combines the elements from left to right with a reducer function.
    !!
    !! Same as the `reducer` form, with the function passed directly. Execution
    !! stops with an error if the sequence is empty.
    !!
    !! @param[in] this
    !! Sequence to fold.
    !! @param[in] f
    !! Function conforming to `function_reducer`.
    !! @param[out] value
    !! The final accumulated value.
    !!
    !! @ingroup group_iterable
    subroutine iterable_reduce_function_reducer(this, f, value)
        class(iterable), intent(in)         :: this
        procedure(function_reducer)         :: f
        class(*), allocatable, intent(out)  :: value
        !private
        class(iterator), allocatable :: it
        class(*), allocatable :: next

        it = this%get_iterator()

        if (.not. it%move_next()) then
            error stop 'iterable%reduce: sequence contains no elements'
        end if

        allocate(value, source=it%current)
        do while (it%move_next())
            next = f(value, it%current)
            call move_alloc(next, value)
        end do
    end subroutine
end module

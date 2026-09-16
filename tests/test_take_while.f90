#include <assertion.inc>

TESTPROGRAM(test_takewhile)
    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_iterator, only : iterator
        use collections_iterable, only : iterable
        use collections_query_take_while
        use collections_query_array
        use test_utils

        TEST('test_takewhile_empty')
            integer(i4) :: values(0)
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_takewhile_all')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 3)
        END_TEST

        TEST('test_takewhile_none')
            integer(i4) :: values(3) = [-1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_takewhile_one')
            integer(i4) :: values(3) = [1_i4, -2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer(i4) :: expected(1) = [1_i4]
            integer :: i

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

            EXPECT_EQ(i, 1)
        END_TEST

        TEST('test_takewhile_stops_at_first_false')
            integer(i4) :: values(5) = [1_i4, 2_i4, -3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 2)
        END_TEST

        TEST('test_takewhile_false_after_first')
            integer(i4) :: values(4) = [1_i4, -2_i4, -3_i4, -4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 1)
        END_TEST

        TEST('test_takewhile_false_at_first')
            integer(i4) :: values(4) = [-1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_takewhile_single_true')
            integer(i4) :: values(1) = [1_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 1_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_takewhile_single_false')
            integer(i4) :: values(1) = [-1_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_takewhile_order')
            integer(i4) :: values(5) = [3_i4, 1_i4, 4_i4, 2_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .takewhile. (predicate(is_less_than_four))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 2)
        END_TEST

        TEST('test_takewhile_character')
            character(len=1) :: values(4) = ['a', 'a', 'b', 'a']
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .takewhile. (predicate(is_a))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (character(len=*))
                    EXPECT_EQ(value, 'a')
                end select
            end do

            EXPECT_EQ(i, 2)
        END_TEST

        TEST('test_takewhile_real')
            real(r8) :: values(4) = [1.0_r8, 2.5_r8, 3.0_r8, -1.0_r8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (real(r8))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 3)
        END_TEST

        TEST('test_takewhile_array_constructor')
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = ([1_i4, 2_i4, 3_i4, -1_i4, 5_i4]) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, i)
                end select
            end do

            EXPECT_EQ(i, 3)
        END_TEST

        TEST('test_takewhile_named_function')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = takewhile(values, predicate(is_less_than_four))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 3)
        END_TEST

        TEST('test_takewhile_reset')
            integer(i4) :: values(4) = [1_i4, 2_i4, -1_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_FALSE(it%move_next())

            call it%reset()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 2)
        END_TEST

        TEST('test_takewhile_reset_after_exhaustion')
            integer(i4) :: values(3) = [1_i4, 2_i4, -1_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            do while (it%move_next())
            end do

            EXPECT_FALSE(it%move_next())

            call it%reset()

            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_takewhile_multiple_passes')
            integer(i4) :: values(4) = [1_i4, 2_i4, -1_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .takewhile. (predicate(is_positive))
            it = query%get_iterator()

            do i = 1, 3
                call it%reset()

                EXPECT_TRUE(it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, 1_i4)
                end select

                EXPECT_TRUE(it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, 2_i4)
                end select

                EXPECT_FALSE(it%move_next())
            end do
        END_TEST

        TEST('test_takewhile_independent_iterators')
            integer(i4) :: values(4) = [1_i4, 2_i4, -1_i4, 4_i4]
            class(iterator), allocatable :: first
            class(iterator), allocatable :: second
            class(iterable), allocatable :: query

            query = (values) .takewhile. (predicate(is_positive))

            first = query%get_iterator()
            second = query%get_iterator()

            EXPECT_TRUE(first%move_next())
            EXPECT_TRUE(second%move_next())

            select type (value => first%current)
            type is (integer(i4))
                EXPECT_EQ(value, 1_i4)
            end select

            select type (value => second%current)
            type is (integer(i4))
                EXPECT_EQ(value, 1_i4)
            end select

            EXPECT_TRUE(first%move_next())
            EXPECT_TRUE(second%move_next())

            select type (value => first%current)
            type is (integer(i4))
                EXPECT_EQ(value, 2_i4)
            end select

            select type (value => second%current)
            type is (integer(i4))
                EXPECT_EQ(value, 2_i4)
            end select
        END_TEST

        TEST('test_takewhile_interface_iterable')
            integer(i4), target :: values(4) = [1_i4, 2_i4, -1_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = takewhile(array(values), predicate(is_positive))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_takewhile_chained_query')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, -1_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = ((values) .takewhile. (predicate(is_less_than_four))) .takewhile. &
                    (predicate(is_positive))

            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_takewhile_chained_to_empty')
            integer(i4) :: values(3) = [-1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = ((values) .takewhile. (predicate(is_positive))) .takewhile. &
                    (predicate(is_positive))

            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_takewhile_i4')
            integer(i4) :: values(4) = [100_i4, 200_i4, 300_i4, -1_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .takewhile. (predicate(is_less_than_300))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 2)
        END_TEST
    end block
END_TESTPROGRAM
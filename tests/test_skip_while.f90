#include <assertion.inc>

TESTPROGRAM(test_skip_while)
    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_iterator, only : iterator
        use collections_iterable, only : iterable
        use collections_query_skip_while
        use collections_query_array
        use test_utils

        TEST('test_skip_while_empty')
            integer(i4) :: values(0)
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: count

            query = (values) .skipwhile. (predicate(is_positive))
            it = query%get_iterator()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do

            EXPECT_EQ(count, 0)
        END_TEST


        TEST('test_skip_while_none')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .skipwhile. (predicate(is_negative))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 4)
        END_TEST


        TEST('test_skip_while_all')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: count

            query = (values) .skipwhile. (predicate(is_positive))
            it = query%get_iterator()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do

            EXPECT_EQ(count, 0)
        END_TEST


        TEST('test_skip_while_first')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .skipwhile. (predicate(is_equal_one))
            it = query%get_iterator()

            i = 1
            do while (it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i + 1))
                end select
                i = i + 1
            end do

            EXPECT_EQ(i, 4)
        END_TEST


        TEST('test_skip_while_middle')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .skipwhile. (predicate(is_less_than_four))
            it = query%get_iterator()

            i = 3
            do while (it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i + 1))
                end select
                i = i + 1
            end do

            EXPECT_EQ(i, 5)
        END_TEST


        TEST('test_skip_while_single_matching')
            integer(i4) :: values(1) = [1_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values) .skipwhile. (predicate(is_positive))
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_skip_while_single_not_matching')
            integer(i4) :: values(1) = [-1_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values) .skipwhile. (predicate(is_positive))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, -1_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_skip_while_preserves_order')
            integer(i4) :: values(6) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4, 6_i4]
            integer(i4) :: expected(4) = [3_i4, 4_i4, 5_i4, 6_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .skipwhile. (predicate(is_less_than_three))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

            EXPECT_EQ(i, 4)
        END_TEST


        TEST('test_skip_while_negative_values')
            integer(i4) :: values(5) = [-5_i4, -4_i4, -3_i4, 1_i4, 2_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .skipwhile. (predicate(is_negative))
            it = query%get_iterator()

            i = 3
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 5)
        END_TEST


        TEST('test_skip_while_real')
            real(r8) :: values(4) = [-2.5_r8, -1.5_r8, 1.5_r8, 2.5_r8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .skipwhile. (predicate(is_negative))
            it = query%get_iterator()

            i = 2
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (real(r8))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 4)
        END_TEST


        TEST('test_skip_while_character')
            character(len=5) :: values(4) = ['aaa  ', 'bbb  ', 'ccc  ', 'ddd  ']
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .skipwhile. (predicate(is_a))
            it = query%get_iterator()

            i = 1
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (character(*))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 4)
        END_TEST


        TEST('test_skip_while_array_constructor')
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = skipwhile([1_i4, 2_i4, 3_i4, 4_i4], predicate(is_less_than_three))
            it = query%get_iterator()

            i = 2
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, i)
                end select
            end do

            EXPECT_EQ(i, 4)
        END_TEST


        TEST('test_skip_while_named_function')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = skipwhile(values, predicate(is_less_than_three))
            it = query%get_iterator()

            i = 2
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 5)
        END_TEST


        TEST('test_skip_while_reset')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values) .skipwhile. (predicate(is_less_than_three))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select

            call it%reset()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select
        END_TEST


        TEST('test_skip_while_reset_after_exhaustion')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values) .skipwhile. (predicate(is_positive))
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())

            call it%reset()

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_skip_while_multiple_passes')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (values) .skipwhile. (predicate(is_less_than_three))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
            end do

            EXPECT_EQ(i, 3)

            call it%reset()

            i = 0
            do while (it%move_next())
                i = i + 1
            end do

            EXPECT_EQ(i, 3)
        END_TEST


        TEST('test_skip_while_independent_iterators')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it1
            class(iterator), allocatable :: it2
            class(iterable), allocatable :: query

            query = (values) .skipwhile. (predicate(is_less_than_three))
            it1 = query%get_iterator()
            it2 = query%get_iterator()

            EXPECT_TRUE(it1%move_next())
            EXPECT_TRUE(it2%move_next())

            select type (value => it1%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select

            select type (value => it2%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select

            EXPECT_TRUE(it1%move_next())
            EXPECT_TRUE(it2%move_next())

            select type (value => it1%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select

            select type (value => it2%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select
        END_TEST


        TEST('test_skip_while_borrowed_iterable')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = skipwhile(array(values), predicate(is_less_than_three))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select
        END_TEST


        TEST('test_skip_while_chained')
            integer(i4) :: values(6) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4, 6_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = ((values) .skipwhile. (predicate(is_less_than_three))) .skipwhile. &
                    (predicate(is_less_than_five))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 5_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 6_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_skip_while_chained_to_empty')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = ((values) .skipwhile. (predicate(is_positive))) .skipwhile. &
                    (predicate(is_negative))
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_skip_while_64bit_integer')
            integer(i4) :: values(4) = [100_i4, 200_i4, 300_i4, 400_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values) .skipwhile. (predicate(is_less_than_300))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 300_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 400_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST
    end block
END_TESTPROGRAM
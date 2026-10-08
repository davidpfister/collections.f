#include <assertion.inc>

TESTPROGRAM(test_iterable_terminal_operations)
    block
        use, intrinsic :: iso_fortran_env, only : &
            i4 => int32, i8 => int64, r4 => real32, r8 => real64

        use collections_iterator, only : iterator
        use collections_iterable, only : iterable, predicate, reducer
        use collections_array, only : array
        use collections_query_where, only : where, operator(.where.)
        use test_utils

        TEST('test_count_empty')
            integer(i4) :: values(0)
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_EQ(query%count(), 0)
        END_TEST


        TEST('test_count')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_EQ(query%count(), 4)
        END_TEST


        TEST('test_count_single')
            integer(i4) :: values(1) = [42_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_EQ(query%count(), 1)
        END_TEST


        TEST('test_is_empty_true')
            integer(i4) :: values(0)
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_TRUE(query%is_empty())
        END_TEST


        TEST('test_is_empty_false')
            integer(i4) :: values(2) = [1_i4, 2_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_FALSE(query%is_empty())
        END_TEST


        TEST('test_includes_present')
            integer(i4) :: values(5) = [1_i4, 4_i4, 7_i4, 9_i4, 12_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_TRUE(query%includes(7_i4))
        END_TEST


        TEST('test_includes_absent')
            integer(i4) :: values(5) = [1_i4, 4_i4, 7_i4, 9_i4, 12_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_FALSE(query%includes(8_i4))
        END_TEST


        TEST('test_includes_negative')
            integer(i4) :: values(4) = [-4_i4, -2_i4, 0_i4, 3_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_TRUE(query%includes(-2_i4))
            EXPECT_FALSE(query%includes(-3_i4))
        END_TEST


        TEST('test_any_empty')
            integer(i4) :: values(0)
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_FALSE(query%any())
        END_TEST


        TEST('test_any_nonempty')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_TRUE(query%any())
        END_TEST


        TEST('test_any_predicate_true')
            integer(i4) :: values(5) = [1_i4, 2_i4, 8_i4, 4_i4, 5_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_TRUE(query%any(predicate(is_even)))
        END_TEST


        TEST('test_any_predicate_false')
            integer(i4) :: values(4) = [1_i4, 3_i4, 5_i4, 7_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_FALSE(query%any(predicate(is_even)))
        END_TEST


        TEST('test_all_true')
            integer(i4) :: values(4) = [2_i4, 4_i4, 6_i4, 8_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_TRUE(query%all(predicate(is_even)))
        END_TEST


        TEST('test_all_false')
            integer(i4) :: values(4) = [2_i4, 4_i4, 5_i4, 8_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_FALSE(query%all(predicate(is_even)))
        END_TEST


        TEST('test_all_empty')
            integer(i4) :: values(0)
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_TRUE(query%all(predicate(is_even)))
        END_TEST


        TEST('test_none_true')
            integer(i4) :: values(4) = [1_i4, 3_i4, 5_i4, 7_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_TRUE(query%none(predicate(is_even)))
        END_TEST


        TEST('test_none_false')
            integer(i4) :: values(4) = [1_i4, 2_i4, 5_i4, 7_i4]
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_FALSE(query%none(predicate(is_even)))
        END_TEST


        TEST('test_none_empty')
            integer(i4) :: values(0)
            class(iterable), allocatable :: query

            query = array(values)

            EXPECT_TRUE(query%none(predicate(is_even)))
        END_TEST


        TEST('test_first')
            integer(i4) :: values(4) = [11_i4, 22_i4, 33_i4, 44_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            value = query%first()

            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 11_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_first_single')
            integer(i4) :: values(1) = [42_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            value = query%first()

            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 42_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_last')
            integer(i4) :: values(4) = [11_i4, 22_i4, 33_i4, 44_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            value = query%last()

            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 44_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_last_single')
            integer(i4) :: values(1) = [42_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            value = query%last()

            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 42_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_single')
            integer(i4) :: values(1) = [42_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            value = query%single()

            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 42_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_first_or_default_nonempty')
            integer(i4) :: values(3) = [5_i4, 6_i4, 7_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            call query%first_or_default(value)

            EXPECT_TRUE(allocated(value))

            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 5_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_first_or_default_empty')
            integer(i4) :: values(0)
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            call query%first_or_default(value)

            EXPECT_FALSE(allocated(value))
        END_TEST


        TEST('test_last_or_default_nonempty')
            integer(i4) :: values(3) = [5_i4, 6_i4, 7_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            call query%last_or_default(value)

            EXPECT_TRUE(allocated(value))

            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 7_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_last_or_default_empty')
            integer(i4) :: values(0)
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            call query%last_or_default(value)

            EXPECT_FALSE(allocated(value))
        END_TEST


        TEST('test_single_or_default_single')
            integer(i4) :: values(1) = [42_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            call query%single_or_default(value)

            EXPECT_TRUE(allocated(value))

            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 42_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_single_or_default_empty')
            integer(i4) :: values(0)
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            call query%single_or_default(value)

            EXPECT_FALSE(allocated(value))
        END_TEST


        TEST('test_sum_integers')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterable), allocatable :: query
            integer(i4) :: value

            query = array(values)
            call query%sum(value)
            EXPECT_EQ(value, 15_i4)
        END_TEST


        TEST('test_sum_negative_integers')
            integer(i4) :: values(4) = [-10_i4, 5_i4, -3_i4, 8_i4]
            class(iterable), allocatable :: query
            integer(i4) :: value

            query = array(values)
            call query%sum(value)

            EXPECT_EQ(value, 0_i4)
        END_TEST


        TEST('test_sum_reals')
            real(r8) :: values(3) = [1.5_r8, 2.5_r8, 3.0_r8]
            class(iterable), allocatable :: query
            real(r8) :: value

            query = array(values)
            call query%sum(value)
            EXPECT_EQ(value, 7.0_r8)
        END_TEST


        TEST('test_product_integers')
            integer(i4) :: values(4) = [2_i4, 3_i4, 4_i4, 5_i4]
            class(iterable), allocatable :: query
            integer(i4) :: value

            query = array(values)
            call query%product(value)

            EXPECT_EQ(value, 120_i4)
        END_TEST


        TEST('test_product_includes_zero')
            integer(i4) :: values(4) = [2_i4, 0_i4, 4_i4, 5_i4]
            class(iterable), allocatable :: query
            integer(i4) :: value

            query = array(values)
            call query%product(value)
            EXPECT_EQ(value, 0_i4)
        END_TEST


        TEST('test_min_integers')
            integer(i4) :: values(5) = [7_i4, 2_i4, 9_i4, -4_i4, 3_i4]
            class(iterable), allocatable :: query
            integer(i4) :: value

            query = array(values)
            call query%min(value)
            EXPECT_EQ(value, -4_i4)
        END_TEST


        TEST('test_min_reals')
            real(r8) :: values(4) = [3.5_r8, -2.0_r8, 7.25_r8, 1.0_r8]
            class(iterable), allocatable :: query
            real(r8) :: value

            query = array(values)
            call query%min(value)
            EXPECT_EQ(value, -2.0_r8)
        END_TEST


        TEST('test_max_integers')
            integer(i4) :: values(5) = [7_i4, 2_i4, 9_i4, -4_i4, 3_i4]
            class(iterable), allocatable :: query
            integer(i4) :: value

            query = array(values)
            call query%max(value)
            EXPECT_EQ(value, 9_i4)
        END_TEST


        TEST('test_max_reals')
            real(r8) :: values(4) = [3.5_r8, -2.0_r8, 7.25_r8, 1.0_r8]
            class(iterable), allocatable :: query
            real(r8) :: value

            query = array(values)
            call query%max(value)
            EXPECT_EQ(value, 7.25_r8)
        END_TEST


        TEST('test_average_integers')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterable), allocatable :: query
            real(r8) :: value

            query = array(values)
            call query%average(value)
            EXPECT_EQ(value, 2.5_r8)
        END_TEST


        TEST('test_average_real32')
            real(r4) :: values(4) = [1.0_r4, 2.0_r4, 3.0_r4, 4.0_r4]
            class(iterable), allocatable :: query
            real(r8) :: value

            query = array(values)
            call query%average(value)
            EXPECT_EQ(value, 2.5_r8)
        END_TEST


        TEST('test_average_real64')
            real(r8) :: values(4) = [1.0_r8, 2.0_r8, 3.0_r8, 4.0_r8]
            class(iterable), allocatable :: query
            real(r8) :: value

            query = array(values)
            call query%average(value)
            EXPECT_EQ(value, 2.5_r8)
        END_TEST


        TEST('test_reduce_sum')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            call query%reduce(add_values, value)
            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 15_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_reduce_product')
            integer(i4) :: values(4) = [2_i4, 3_i4, 4_i4, 5_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            call query%reduce(reducer(multiply_values), value)
            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 120_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_reduce_subtract_values')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)
            call query%reduce(reducer(subtract_values), value)
            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, -8_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_terminal_operations_on_filtered_query')
            integer(i4) :: values(6) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4, 6_i4]
            class(iterable), allocatable :: source
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            source = array(values)
            query = (source) .where. (predicate(is_even))

            EXPECT_EQ(query%count(), 3)
            EXPECT_TRUE(query%includes(4_i4))
            EXPECT_TRUE(query%all(predicate(is_even)))

            value = query%first()
            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 2_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST


        TEST('test_terminal_operations_do_not_consume_iterable')
            integer(i4) :: values(4) = [10_i4, 20_i4, 30_i4, 40_i4]
            class(iterable), allocatable :: query
            class(*), allocatable :: value

            query = array(values)

            EXPECT_EQ(query%count(), 4)

            value = query%first()

            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 10_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_EQ(query%count(), 4)

            value = query%last()

            select type (value)
            type is (integer(i4))
                EXPECT_EQ(value, 40_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_EQ(query%count(), 4)
        END_TEST
    end block
END_TESTPROGRAM
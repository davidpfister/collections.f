#include <assertion.inc>

TESTPROGRAM(test_concat)

    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_iterator, only : iterator
        use collections_iterable, only : iterable
        use collections_query_concat
        use collections_query_array
        use test_utils

        TEST('test_concat_empty_first')
            integer(i4) :: first(0)
            integer(i4) :: second(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i
            
            query = (first) .concat. (second)
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
            i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, second(i))
                end select
            end do

        END_TEST

        TEST('test_concat_empty_second')
            integer(i4) :: first(3) = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(0)
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (first) .concat. (second)
            it = query%get_iterator()

            do i = 1, 3
                EXPECT_TRUE(it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, int(i, i4))
                end select
            end do

            EXPECT_TRUE(.not. it%move_next())

        END_TEST

        TEST('test_concat_both_empty')
            integer(i4) :: first(0)
            integer(i4) :: second(0)
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (first) .concat. (second)
            it = query%get_iterator()

            EXPECT_TRUE(.not. it%move_next())

        END_TEST

        TEST('test_concat_single_elements')
            integer(i4) :: first(1) = [10_i4]
            integer(i4) :: second(1) = [20_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (first) .concat. (second)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 10_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 20_i4)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST

        TEST('test_concat_preserves_order')
            integer(i4) :: first(3) = [1_i4, 3_i4, 5_i4]
            integer(i4) :: second(3) = [2_i4, 4_i4, 6_i4]
            integer(i4) :: expected(6) = [1_i4, 3_i4, 5_i4, 2_i4, 4_i4, 6_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (first) .concat. (second)
            it = query%get_iterator()

            do i = 1, 6
                EXPECT_TRUE(it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

            EXPECT_TRUE(.not. it%move_next())

        END_TEST

        TEST('test_concat_negative_values')
            integer(i4) :: first(3) = [-3_i4, -2_i4, -1_i4]
            integer(i4) :: second(3) = [-6_i4, -5_i4, -4_i4]
            class(iterator), allocatable :: it
            integer(i4) :: expected(6) = [-3_i4, -2_i4, -1_i4, -6_i4, -5_i4, -4_i4]
            class(iterable), allocatable :: query
            integer :: i

            query = (first) .concat. (second)
            it = query%get_iterator()

            do i = 1, 6
                EXPECT_TRUE(it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

        END_TEST

        TEST('test_concat_iterable_iterable')
            integer(i4) :: first(3) = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(3) = [4_i4, 5_i4, 6_i4]
            class(iterable), allocatable :: a
            class(iterable), allocatable :: b
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            allocate(a, source=array(first))
            allocate(b, source=array(second))

            query = concat(a, b)
            it = query%get_iterator()

            do i = 1, 6
                EXPECT_TRUE(it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, int(i, i4))
                end select
            end do

            EXPECT_TRUE(.not. it%move_next())

        END_TEST

        TEST('test_concat_iterable_array')
            integer(i4) :: first(3) = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(3) = [4_i4, 5_i4, 6_i4]
            class(iterable), allocatable :: source
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            allocate(source, source=array(first))

            query = (source) .concat. (second)
            it = query%get_iterator()

            do i = 1, 6
                EXPECT_TRUE(it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, int(i, i4))
                end select
            end do

        END_TEST

        TEST('test_concat_array_iterable')
            integer(i4) :: first(3) = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(3) = [4_i4, 5_i4, 6_i4]
            class(iterable), allocatable :: source
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            allocate(source, source=array(second))

            query = (first) .concat. (source)
            it = query%get_iterator()

            do i = 1, 6
                EXPECT_TRUE(it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, int(i, i4))
                end select
            end do

        END_TEST

        TEST('test_concat_reset')
            integer(i4) :: first(3) = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(2) = [4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            
            query = (first) .concat. (second)
            it = query%get_iterator()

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

            call it%reset()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 1_i4)
            end select

        END_TEST

        TEST('test_concat_reset_after_second_source')
            integer(i4) :: first(2) = [1_i4, 2_i4]
            integer(i4) :: second(2) = [3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (first) .concat. (second)
            it = query%get_iterator()

            do while (it%move_next())
            end do

            call it%reset()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 1_i4)
            end select

        END_TEST

        TEST('test_concat_multiple_passes')
            integer(i4) :: first(2) = [1_i4, 2_i4]
            integer(i4) :: second(2) = [3_i4, 4_i4]
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it
            integer :: i

            allocate(query, source=(first) .concat. (second))

            do i = 1, 3
                it = query%get_iterator()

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

                EXPECT_TRUE(it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, 3_i4)
                end select

                EXPECT_TRUE(it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, 4_i4)
                end select

                EXPECT_TRUE(.not. it%move_next())
            end do

        END_TEST

        TEST('test_concat_current_changes')
            integer(i4) :: first(2) = [10_i4, 20_i4]
            integer(i4) :: second(2) = [30_i4, 40_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (first) .concat. (second)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 10_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 20_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 30_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 40_i4)
            end select

        END_TEST

        TEST('test_concat_real')
            real(r8) :: first(2) = [1.5_r8, 2.5_r8]
            real(r8) :: second(2) = [3.5_r8, 4.5_r8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (first) .concat. (second)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (real(r8))
                EXPECT_EQ(value, 1.5_r8)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (real(r8))
                EXPECT_EQ(value, 2.5_r8)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (real(r8))
                EXPECT_EQ(value, 3.5_r8)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (real(r8))
                EXPECT_EQ(value, 4.5_r8)
            end select

        END_TEST

        TEST('test_concat_strings')
            character(len=5) :: first(2) = ["one  ", "two  "]
            character(len=5) :: second(2) = ["three", "four "]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (first) .concat. (second)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (character(*))
                EXPECT_EQ(trim(value), "one")
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (character(*))
                EXPECT_EQ(trim(value), "two")
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (character(*))
                EXPECT_EQ(trim(value), "three")
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (character(*))
                EXPECT_EQ(trim(value), "four")
            end select

        END_TEST

        TEST('test_concat_query_is_iterable')
            integer(i4) :: first(2) = [1_i4, 2_i4]
            integer(i4) :: second(2) = [3_i4, 4_i4]
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            allocate(query, source=(first) .concat. (second))

            it = query%get_iterator()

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

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select

        END_TEST

        TEST('test_concat_chained')
            integer(i4) :: first(2) = [1_i4, 2_i4]
            integer(i4) :: second(2) = [3_i4, 4_i4]
            integer(i4) :: third(2) = [5_i4, 6_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (first) .concat. ((second) .concat. (third))
            it = query%get_iterator()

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

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select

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

            EXPECT_TRUE(.not. it%move_next())

        END_TEST

        TEST('test_concat_chained_empty')
            integer(i4) :: empty(0)
            integer(i4) :: first(2) = [1_i4, 2_i4]
            integer(i4) :: second(2) = [3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (empty) .concat. ((first) .concat. (second))
            it = query%get_iterator()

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

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST

        TEST('test_concat_function')
            integer(i4) :: first(2) = [1_i4, 2_i4]
            integer(i4) :: second(2) = [3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = concat(first, second)
            it = query%get_iterator()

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

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST
    end block
END_TESTPROGRAM
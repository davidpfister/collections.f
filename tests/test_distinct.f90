#include <assertion.inc>

TESTPROGRAM(test_distinct)
    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_iterator, only : iterator
        use collections_iterable, only : iterable
        use collections_query_distinct
        use collections_query_take, only: operator(.take.)
        use collections_query_source, only: borrow
        use collections_query_array
        use test_utils

        TEST('test_distinct_empty')
            integer(i4) :: values(0)
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .distinct. values
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_distinct_no_duplicates')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .distinct. values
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

        TEST('test_distinct_all_duplicates')
            integer(i4) :: values(4) = [1_i4, 1_i4, 1_i4, 1_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .distinct. values
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 1_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_distinct_duplicates')
            integer(i4) :: values(7) = [1_i4, 2_i4, 1_i4, 3_i4, 2_i4, 4_i4, 3_i4]
            integer(i4) :: expected(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .distinct. values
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

        TEST('test_distinct_preserves_order')
            integer(i4) :: values(8) = [4_i4, 2_i4, 4_i4, 1_i4, 2_i4, 3_i4, 1_i4, 5_i4]
            integer(i4) :: expected(5) = [4_i4, 2_i4, 1_i4, 3_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .distinct. values
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

            EXPECT_EQ(i, 5)
        END_TEST

        TEST('test_distinct_single')
            integer(i4) :: values(1) = [42_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .distinct. values
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 42_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_distinct_repeated_single')
            integer(i4) :: values(5) = [7_i4, 7_i4, 7_i4, 7_i4, 7_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .distinct. values
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 7_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_distinct_negative')
            integer(i4) :: values(7) = [-2_i4, -1_i4, -2_i4, 0_i4, -1_i4, 1_i4, 0_i4]
            integer(i4) :: expected(4) = [-2_i4, -1_i4, 0_i4, 1_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .distinct. values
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

        TEST('test_distinct_zero')
            integer(i4) :: values(6) = [0_i4, 1_i4, 0_i4, 2_i4, 0_i4, 1_i4]
            integer(i4) :: expected(3) = [0_i4, 1_i4, 2_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .distinct. values
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

            EXPECT_EQ(i, 3)
        END_TEST

        TEST('test_distinct_real')
            real(r8) :: values(6) = [1.0_r8, 2.5_r8, 1.0_r8, 3.0_r8, 2.5_r8, 4.0_r8]
            real(r8) :: expected(4) = [1.0_r8, 2.5_r8, 3.0_r8, 4.0_r8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .distinct. values
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (real(r8))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

            EXPECT_EQ(i, 4)
        END_TEST

        TEST('test_distinct_character')
            character(len=1) :: values(7) = ['a', 'b', 'a', 'c', 'b', 'd', 'c']
            character(len=1) :: expected(4) = ['a', 'b', 'c', 'd']
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .distinct. values
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (character(len=*))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

            EXPECT_EQ(i, 4)
        END_TEST

        TEST('test_distinct_array_constructor')
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer(i4) :: expected(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            integer :: i

            query = .distinct. [1_i4, 2_i4, 1_i4, 3_i4, 2_i4, 4_i4]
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

        TEST('test_distinct_named_function')
            integer(i4) :: values(6) = [1_i4, 2_i4, 1_i4, 3_i4, 2_i4, 3_i4]
            integer(i4) :: expected(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = distinct(values)
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

            EXPECT_EQ(i, 3)
        END_TEST

        TEST('test_distinct_reset')
            integer(i4) :: values(6) = [1_i4, 2_i4, 1_i4, 3_i4, 2_i4, 3_i4]
            integer(i4) :: expected(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .distinct. values
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())

            call it%reset()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

            EXPECT_EQ(i, 3)
        END_TEST

        TEST('test_distinct_reset_after_exhaustion')
            integer(i4) :: values(5) = [1_i4, 2_i4, 1_i4, 3_i4, 2_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .distinct. values
            it = query%get_iterator()

            do while (it%move_next())
            end do

            EXPECT_FALSE(it%move_next())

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

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_distinct_multiple_passes')
            integer(i4) :: values(5) = [1_i4, 2_i4, 1_i4, 3_i4, 2_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: pass

            query = .distinct. values
            it = query%get_iterator()

            do pass = 1, 3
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

                EXPECT_TRUE(it%move_next())
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, 3_i4)
                end select

                EXPECT_FALSE(it%move_next())
            end do
        END_TEST

        TEST('test_distinct_independent_iterators')
            integer(i4) :: values(5) = [1_i4, 2_i4, 1_i4, 3_i4, 2_i4]
            class(iterator), allocatable :: first
            class(iterator), allocatable :: second
            class(iterable), allocatable :: query

            query = .distinct. values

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

        TEST('test_distinct_borrowed_iterable')
            integer(i4), target :: values(6) = [1_i4, 2_i4, 1_i4, 3_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            class(iterable), allocatable :: ar
            
            ar = array(values)

            query = distinct(borrow(ar))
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

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_distinct_chained_query')
            integer(i4) :: values(8) = [1_i4, 2_i4, 1_i4, 3_i4, 2_i4, 4_i4, 3_i4, 5_i4]
            integer(i4) :: expected(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (.distinct. (values)) .take. 7
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

            EXPECT_EQ(i, 5)
        END_TEST

        TEST('test_distinct_chained_to_empty')
            integer(i4) :: values(4) = [1_i4, 1_i4, 1_i4, 1_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .distinct. (values .take. 0)
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_distinct_int8')
            integer(int8) :: values(6) = [100_int8, 200_int8, 100_int8, 300_int8, 200_int8, 400_int8]
            integer(int8) :: expected(4) = [100_int8, 200_int8, 300_int8, 400_int8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .distinct. values
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(int8))
                    EXPECT_EQ(value, expected(i))
                end select
            end do

            EXPECT_EQ(i, 4)
        END_TEST
    end block
END_TESTPROGRAM
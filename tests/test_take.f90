#include <assertion.inc>

TESTPROGRAM(test_take)
    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_iterator, only : iterator
        use collections_iterable, only : iterable
        use collections_query_take
        use collections_query_array
        use test_utils

        TEST('test_take_zero')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: count

            query = values .take. 0
            it = query%get_iterator()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do

            EXPECT_EQ(count, 0)
        END_TEST


        TEST('test_take_one')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: count

            query = values .take. 1
            it = query%get_iterator()

            count = 0
            do while (it%move_next())
                count = count + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(count))
                end select
            end do

            EXPECT_EQ(count, 1)
        END_TEST


        TEST('test_take_all')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .take. 3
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


        TEST('test_take_more_than_size')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .take. 10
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


        TEST('test_take_negative')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: count

            query = (values) .take. (-1)
            it = query%get_iterator()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do

            EXPECT_EQ(count, 0)
        END_TEST


        TEST('test_take_empty')
            integer(i4) :: values(0)
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: count

            query = values .take. 2
            it = query%get_iterator()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do

            EXPECT_EQ(count, 0)
        END_TEST


        TEST('test_take_single_keep')
            integer(i4) :: values(1) = [42_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = values .take. 1
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 42_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_take_single_remove')
            integer(i4) :: values(1) = [42_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = values .take. 0
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_take_preserves_order')
            integer(i4) :: values(5) = [10_i4, 20_i4, 30_i4, 40_i4, 50_i4]
            integer(i4) :: expected(3) = [10_i4, 20_i4, 30_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .take. 3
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


        TEST('test_take_negative_values')
            integer(i4) :: values(5) = [-5_i4, -4_i4, -3_i4, -2_i4, -1_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .take. 2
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


        TEST('test_take_real')
            real(r8) :: values(4) = [1.5_r8, 2.5_r8, 3.5_r8, 4.5_r8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .take. 2
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (real(r8))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 2)
        END_TEST


        TEST('test_take_character')
            character(len=5) :: values(4) = ['one  ', 'two  ', 'three', 'four ']
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .take. 2
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (character(*))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 2)
        END_TEST


        TEST('test_take_array_constructor')
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = take([1_i4, 2_i4, 3_i4, 4_i4], 2)
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, i)
                end select
            end do

            EXPECT_EQ(i, 2)
        END_TEST


        TEST('test_take_named_function')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = take(values, 2)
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


        TEST('test_take_reset')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = values .take. 3
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 1_i4)
            end select

            call it%reset()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 1_i4)
            end select
        END_TEST


        TEST('test_take_reset_after_exhaustion')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = values .take. 2
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_FALSE(it%move_next())

            call it%reset()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 1_i4)
            end select
        END_TEST


        TEST('test_take_multiple_passes')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .take. 3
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


        TEST('test_take_independent_iterators')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it1
            class(iterator), allocatable :: it2
            class(iterable), allocatable :: query

            query = values .take. 2
            it1 = query%get_iterator()
            it2 = query%get_iterator()

            EXPECT_TRUE(it1%move_next())
            EXPECT_TRUE(it2%move_next())

            select type (value => it1%current)
            type is (integer(i4))
                EXPECT_EQ(value, 1_i4)
            end select

            select type (value => it2%current)
            type is (integer(i4))
                EXPECT_EQ(value, 1_i4)
            end select

            EXPECT_TRUE(it1%move_next())
            EXPECT_TRUE(it2%move_next())

            select type (value => it1%current)
            type is (integer(i4))
                EXPECT_EQ(value, 2_i4)
            end select

            select type (value => it2%current)
            type is (integer(i4))
                EXPECT_EQ(value, 2_i4)
            end select

            EXPECT_FALSE(it1%move_next())
            EXPECT_FALSE(it2%move_next())
        END_TEST


        TEST('test_take_borrowed_iterable')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = take(array(values), 2)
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

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_take_chained')
            integer(i4) :: values(6) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4, 6_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values .take. 5) .take. 2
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

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_take_chained_to_empty')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values .take. 0) .take. 2
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_take_64bit_integer')
            integer(int8) :: values(4) = [100_int8, 200_int8, 300_int8, 400_int8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = values .take. 2
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(int8))
                EXPECT_EQ(value, 100_int8)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(int8))
                EXPECT_EQ(value, 200_int8)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST
    end block
END_TESTPROGRAM
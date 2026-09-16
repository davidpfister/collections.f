#include <assertion.inc>

TESTPROGRAM(test_skip)
    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                r4 => real32, r8 => real64, r16 => real128
        use collections_iterator, only : iterator
        use collections_iterable, only : iterable
        use collections_query_skip
        use collections_query_array
        use test_utils

        TEST('test_skip_zero')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .skip. 0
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


        TEST('test_skip_one')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .skip. 1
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


        TEST('test_skip_all')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: count

            query = values .skip. 3
            it = query%get_iterator()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do

            EXPECT_EQ(count, 0)
        END_TEST


        TEST('test_skip_more_than_size')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: count

            query = values .skip. 10
            it = query%get_iterator()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do

            EXPECT_EQ(count, 0)
        END_TEST


        TEST('test_skip_empty')
            integer(i4) :: values(0)
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: count

            query = values .skip. 2
            it = query%get_iterator()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do

            EXPECT_EQ(count, 0)
        END_TEST


        TEST('test_skip_single_keep')
            integer(i4) :: values(1) = [42_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = values .skip. 0
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 42_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_skip_single_remove')
            integer(i4) :: values(1) = [42_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = values .skip. 1
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_skip_preserves_order')
            integer(i4) :: values(5) = [10_i4, 20_i4, 30_i4, 40_i4, 50_i4]
            integer(i4) :: expected(3) = [30_i4, 40_i4, 50_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .skip. 2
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


        TEST('test_skip_negative_values')
            integer(i4) :: values(5) = [-5_i4, -4_i4, -3_i4, -2_i4, -1_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .skip. 2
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


        TEST('test_skip_real')
            real(r8) :: values(4) = [1.5_r8, 2.5_r8, 3.5_r8, 4.5_r8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .skip. 2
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


        TEST('test_skip_character')
            character(len=5) :: values(4) = ['one  ', 'two  ', 'three', 'four ']
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .skip. 2
            it = query%get_iterator()

            i = 2
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (character(*))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 4)
        END_TEST


        TEST('test_skip_array_constructor')
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = skip([1_i4, 2_i4, 3_i4, 4_i4], 2)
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


        TEST('test_skip_named_function')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = skip(values, 2)
            it = query%get_iterator()

            i = 2
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_EQ(i, 4)
        END_TEST


        TEST('test_skip_reset')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = values .skip. 2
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


        TEST('test_skip_reset_after_exhaustion')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = values .skip. 2
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_FALSE(it%move_next())

            call it%reset()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select
        END_TEST


        TEST('test_skip_multiple_passes')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = values .skip. 2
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


        TEST('test_skip_independent_iterators')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it1
            class(iterator), allocatable :: it2
            class(iterable), allocatable :: query

            query = values .skip. 2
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


        TEST('test_skip_borrowed_iterable')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = skip(array(values), 2)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select
        END_TEST


        TEST('test_skip_chained')
            integer(i4) :: values(6) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4, 6_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values .skip. 2) .skip. 2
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


        TEST('test_skip_chained_to_empty')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (values .skip. 3) .skip. 2
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_skip_64bit_integer')
            integer(int8) :: values(4) = [100_int8, 200_int8, 300_int8, 400_int8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = values .skip. 2
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(int8))
                EXPECT_EQ(value, 300_int8)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(int8))
                EXPECT_EQ(value, 400_int8)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST
    end block
END_TESTPROGRAM
#include <assertion.inc>

TESTPROGRAM(test_reverse)

    block
        use, intrinsic :: iso_fortran_env, only : i1 => int8, i2 => int16, i4 => int32, &
                                                  int8 => int64, r4 => real32, r8 => real64, r16 => real128
        use collections_iterator, only : iterator
        use collections_iterable, only : iterable
        use collections_query_take, only: operator(.take.)
        use collections_query_where, only: operator(.where.), predicate
        use collections_query_source, only: borrow
        use collections_query_reverse
        use collections_query_array
        use test_utils

        TEST('test_reverse_empty')
            integer(i4) :: values(0)
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .reverse. (values)
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_reverse_single')
            integer(i4) :: values(1) = [42_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .reverse. (values)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 42_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_reverse_order')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .reverse. (values)
            it = query%get_iterator()

            do i = 1, 5
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, 6_i4 - i)
                end select
            end do

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_reverse_duplicates')
            integer(i4) :: values(6) = [1_i4, 2_i4, 2_i4, 3_i4, 1_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .reverse. (values)
            it = query%get_iterator()

            do i = 6, 1, -1
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_reverse_negative')
            integer(i4) :: values(5) = [-1_i4, -2_i4, -3_i4, -4_i4, -5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .reverse. (values)
            it = query%get_iterator()

            do i = 5, 1, -1
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, -int(i, i4))
                end select
            end do
        END_TEST

        TEST('test_reverse_zero')
            integer(i4) :: values(5) = [0_i4, 1_i4, 0_i4, 2_i4, 0_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .reverse. (values)
            it = query%get_iterator()

            do i = 5, 1, -1
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do
        END_TEST

        TEST('test_reverse_real')
            real(r8) :: values(4) = [1.5_r8, 2.5_r8, 3.5_r8, 4.5_r8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .reverse. (values)
            it = query%get_iterator()

            do i = 4, 1, -1
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (real(r8))
                    EXPECT_EQ(value, values(i))
                end select
            end do
        END_TEST

        TEST('test_reverse_character')
            character(len=5) :: values(4) = ['one  ', 'two  ', 'three', 'four ']
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .reverse. (values)
            it = query%get_iterator()

            do i = 4, 1, -1
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (character(*))
                    EXPECT_EQ(value, values(i))
                end select
            end do
        END_TEST

        TEST('test_reverse_array_constructor')
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .reverse. ([1_i4, 2_i4, 3_i4, 4_i4])
            it = query%get_iterator()

            do i = 4, 1, -1
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, i)
                end select
            end do

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_reverse_named_function')
            integer(i4) :: values(4) = [10_i4, 20_i4, 30_i4, 40_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = reverse(values)
            it = query%get_iterator()

            do i = 4, 1, -1
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, values(i))
                end select
            end do
        END_TEST

        TEST('test_reverse_reset')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .reverse. (values)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select

            call it%reset()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select
        END_TEST

        TEST('test_reverse_reset_after_exhaustion')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .reverse. (values)
            it = query%get_iterator()

            do while (it%move_next())
            end do

            EXPECT_FALSE(it%move_next())

            call it%reset()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select
        END_TEST

        TEST('test_reverse_multiple_passes')
            integer(i4) :: values(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: pass, i

            query = .reverse. (values)
            it = query%get_iterator()

            do pass = 1, 3
                do i = 3, 1, -1
                    EXPECT_TRUE(it%move_next())

                    select type (value => it%current)
                    type is (integer(i4))
                        EXPECT_EQ(value, i)
                    end select
                end do

                EXPECT_FALSE(it%move_next())

                if (pass < 3) call it%reset()
            end do
        END_TEST

        TEST('test_reverse_independent_iterators')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it1, it2
            class(iterable), allocatable :: query

            query = .reverse. (values)

            it1 = query%get_iterator()
            it2 = query%get_iterator()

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
        END_TEST

        TEST('test_reverse_borrowed_iterable')
            integer(i4) :: values(4) = [1_i4, 2_i4, 3_i4, 4_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            class(iterable), allocatable :: ar
            
            ar = array(values)
            
            query = .reverse. (borrow(ar))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 3_i4)
            end select
        END_TEST

        TEST('test_reverse_chained')
            integer(i4) :: values(5) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (.reverse. (values)) .take. 3
            it = query%get_iterator()

            do i = 1, 3
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, 6_i4 - i)
                end select
            end do

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_reverse_chained_empty')
            integer(i4) :: values(0)
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (.reverse. (values)) .where. (predicate(is_positive))
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_reverse_int64')
            integer(int8) :: values(4) = [100_int8, 200_int8, 300_int8, 400_int8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .reverse. (values)
            it = query%get_iterator()

            do i = 4, 1, -1
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (integer(int8))
                    EXPECT_EQ(value, values(i))
                end select
            end do
        END_TEST

        TEST('test_reverse_preserves_identity')
            integer(i4), target :: values(4) = [10_i4, 20_i4, 30_i4, 40_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .reverse. (values)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 40_i4)
                EXPECT_TRUE(associated(it%current))
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 30_i4)
                EXPECT_TRUE(associated(it%current))
            end select
        END_TEST

    end block

END_TESTPROGRAM
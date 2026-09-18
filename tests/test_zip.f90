#include <assertion.inc>

TESTPROGRAM(test_zip)
    block
        use, intrinsic :: iso_fortran_env, only : i4 => int32, r8 => real64
        use collections_iterator, only : iterator
        use collections_iterable, only : iterable
        use collections_query_zip
        use collections_array
        use collections_tuple
        use collections_query_select
        use test_utils

        TEST('test_zip_two_arrays')
            integer(i4) :: first(3)  = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(3) = [10_i4, 20_i4, 30_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
                select type (value => it%current)
                type is (tuple)
                    select type (a => value%get(1))
                    type is (integer(i4))
                        EXPECT_EQ(a, first(i))
                    end select
                    select type (b => value%get(2))
                    type is (integer(i4))
                        EXPECT_EQ(b, second(i))
                    end select
                end select
            end do

            EXPECT_EQ(i, 3)
        END_TEST


        TEST('test_zip_empty_first')
            integer(i4) :: first(0)
            integer(i4) :: second(3) = [1_i4, 2_i4, 3_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_zip_empty_second')
            integer(i4) :: first(3) = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(0)
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_zip_both_empty')
            integer(i4) :: first(0)
            integer(i4) :: second(0)
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_zip_first_shorter')
            integer(i4) :: first(2)  = [1_i4, 2_i4]
            integer(i4) :: second(4) = [10_i4, 20_i4, 30_i4, 40_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
            end do

            EXPECT_EQ(i, 2)
        END_TEST


        TEST('test_zip_second_shorter')
            integer(i4) :: first(4)  = [1_i4, 2_i4, 3_i4, 4_i4]
            integer(i4) :: second(2) = [10_i4, 20_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
            end do

            EXPECT_EQ(i, 2)
        END_TEST


        TEST('test_zip_single_elements')
            integer(i4) :: first(1)  = [42_i4]
            integer(i4) :: second(1) = [-7_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (tuple)
                select type (a => value%get(1))
                type is (integer(i4))
                    EXPECT_EQ(a, 42_i4)
                end select

                select type (b => value%get(2))
                type is (integer(i4))
                    EXPECT_EQ(b, -7_i4)
                end select
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_zip_negative_values')
            integer(i4) :: first(3)  = [-1_i4, -2_i4, -3_i4]
            integer(i4) :: second(3) = [10_i4, -20_i4, 30_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (tuple)
                select type (a => value%get(1))
                type is (integer(i4))
                    EXPECT_EQ(a, -1_i4)
                end select
                select type (b => value%get(2))
                type is (integer(i4))
                    EXPECT_EQ(b, 10_i4)
                end select
            end select
        END_TEST


        TEST('test_zip_order')
            integer(i4) :: first(4)  = [4_i4, 1_i4, 3_i4, 2_i4]
            integer(i4) :: second(4) = [40_i4, 10_i4, 30_i4, 20_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1

                select type (value => it%current)
                type is (tuple)
                    select type (a => value%get(1))
                    type is (integer(i4))
                        EXPECT_EQ(a, first(i))
                    end select

                    select type (b => value%get(2))
                    type is (integer(i4))
                        EXPECT_EQ(b, second(i))
                    end select
                end select
            end do
        END_TEST


        TEST('test_zip_named_selector')
            integer(i4) :: first(3)  = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(3) = [10_i4, 20_i4, 30_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (tuple(first, second)) .zip. (zip_selector(add_values))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 11_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 22_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 33_i4)
            end select

            EXPECT_FALSE(it%move_next())
        END_TEST


        TEST('test_zip_selector_first_shorter')
            integer(i4) :: first(2)  = [1_i4, 2_i4]
            integer(i4) :: second(4) = [10_i4, 20_i4, 30_i4, 40_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (tuple(first, second)) .zip. (zip_selector(add_values))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
            end do

            EXPECT_EQ(i, 2)
        END_TEST


        TEST('test_zip_selector_second_shorter')
            integer(i4) :: first(4)  = [1_i4, 2_i4, 3_i4, 4_i4]
            integer(i4) :: second(2) = [10_i4, 20_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = (tuple(first, second)) .zip. (zip_selector(add_values))
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
            end do

            EXPECT_EQ(i, 2)
        END_TEST


        TEST('test_zip_reset')
            integer(i4) :: first(3)  = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(3) = [10_i4, 20_i4, 30_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (tuple)
                select type (a => value%get(1))
                type is (integer(i4))
                    EXPECT_EQ(a, 1_i4)
                end select
            end select

            call it%reset()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (tuple)
                select type (a => value%get(1))
                type is (integer(i4))
                    EXPECT_EQ(a, 1_i4)
                end select
            end select
        END_TEST


        TEST('test_zip_reset_after_exhaustion')
            integer(i4) :: first(2)  = [1_i4, 2_i4]
            integer(i4) :: second(2) = [10_i4, 20_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: i

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            do while (it%move_next())
            end do

            EXPECT_FALSE(it%move_next())

            call it%reset()

            i = 0
            do while (it%move_next())
                i = i + 1
            end do

            EXPECT_EQ(i, 2)
        END_TEST


        TEST('test_zip_multiple_passes')
            integer(i4) :: first(3)  = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(3) = [10_i4, 20_i4, 30_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query
            integer :: count

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do
            EXPECT_EQ(count, 3)

            call it%reset()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do
            EXPECT_EQ(count, 3)

            call it%reset()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do
            EXPECT_EQ(count, 3)
        END_TEST


        TEST('test_zip_independent_iterators')
            integer(i4) :: first(3)  = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(3) = [10_i4, 20_i4, 30_i4]
            class(iterator), allocatable :: first_it
            class(iterator), allocatable :: second_it
            class(iterable), allocatable :: query

            query = .zip. tuple(first, second)

            first_it = query%get_iterator()
            second_it = query%get_iterator()

            EXPECT_TRUE(first_it%move_next())
            EXPECT_TRUE(second_it%move_next())

            select type (value => first_it%current)
            type is (tuple)
                select type (a => value%get(1))
                type is (integer(i4))
                    EXPECT_EQ(a, 1_i4)
                end select
            end select

            EXPECT_TRUE(first_it%move_next())

            select type (value => second_it%current)
            type is (tuple)
                select type (a => value%get(1))
                type is (integer(i4))
                    EXPECT_EQ(a, 1_i4)
                end select
            end select
        END_TEST


        TEST('test_zip_iterable_sources')
            integer(i4) :: first_values(3)  = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second_values(3) = [10_i4, 20_i4, 30_i4]
            class(iterable), allocatable :: first
            class(iterable), allocatable :: second
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it
            integer :: i

            first  = array(first_values)
            second = array(second_values)

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
            end do

            EXPECT_EQ(i, 3)
        END_TEST


        TEST('test_zip_array_and_iterable')
            integer(i4) :: first_values(3) = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second_values(3) = [10_i4, 20_i4, 30_i4]
            class(iterable), allocatable :: second
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it
            integer :: i

            second = array(second_values)

            query = .zip. tuple(first_values, second)
            it = query%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
            end do

            EXPECT_EQ(i, 3)
        END_TEST


        TEST('test_zip_chained_query')
            integer(i4) :: first(5)  = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4]
            integer(i4) :: second(5) = [10_i4, 20_i4, 30_i4, 40_i4, 50_i4]
            class(iterable), allocatable :: zipped
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it
            integer :: i

            query = .zip. tuple(first, second)

            ! Adjust this part to the exact query operator you want to test.
            zipped = query
            it = zipped%get_iterator()

            i = 0
            do while (it%move_next())
                i = i + 1
            end do

            EXPECT_EQ(i, 5)
        END_TEST


        TEST('test_zip_real_values')
            real(r8) :: first(3)  = [1.5_r8, 2.5_r8, 3.5_r8]
            real(r8) :: second(3) = [10.5_r8, 20.5_r8, 30.5_r8]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = .zip. tuple(first, second)
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (tuple)
                select type (a => value%get(1))
                type is (real(r8))
                    EXPECT_EQ(a, 1.5_r8)
                end select

                select type (b => value%get(2))
                type is (real(r8))
                    EXPECT_EQ(b, 10.5_r8)
                end select
            end select
        END_TEST


        TEST('test_zip_selector_reset')
            integer(i4) :: first(3)  = [1_i4, 2_i4, 3_i4]
            integer(i4) :: second(3) = [10_i4, 20_i4, 30_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (tuple(first, second)) .zip. (zip_selector(add_values))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 11_i4)
            end select

            call it%reset()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 11_i4)
            end select
        END_TEST


        TEST('test_zip_selector_negative_values')
            integer(i4) :: first(3)  = [-1_i4, -2_i4, -3_i4]
            integer(i4) :: second(3) = [10_i4, 20_i4, 30_i4]
            class(iterator), allocatable :: it
            class(iterable), allocatable :: query

            query = (tuple(first, second)) .zip. (zip_selector(add_values))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 9_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 18_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 27_i4)
            end select
        END_TEST
    end block
END_TESTPROGRAM
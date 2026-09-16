#include <assertion.inc>
TESTPROGRAM(test_select)

    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_iterator, only : iterator
        use collections_iterable, only : iterable
        use collections_query_select
        use collections_query_array
        use test_utils    
        
        TEST('test_select_empty')
            integer(i4), allocatable :: values(:)
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            allocate(values(0))

            query = (values) .select. (selector(double_integer))
            it = query%get_iterator()

            EXPECT_TRUE(.not. it%move_next())

            call it%reset()

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_single')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = ([42_i4]) .select. (selector(double_integer))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 84_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_order')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it
            integer(i4), dimension(5) :: expected
            integer :: i

            expected = [20_i4, 40_i4, 60_i4, 80_i4, 100_i4]

            query = ([10_i4, 20_i4, 30_i4, 40_i4, 50_i4]) .select. (selector(double_integer))

            it = query%get_iterator()

            do i = 1, 5
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_TRUE(value == expected(i))
                class default
                    EXPECT_TRUE(.false.)
                end select
            end do

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_iterator_reset')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = ([10_i4, 20_i4, 30_i4]) .select. (selector(double_integer))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 20_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 40_i4)
            end select

            call it%reset()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 20_i4)
            end select

        END_TEST


        TEST('test_select_negative_values')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = ([-5_i4, -1_i4, 0_i4, 1_i4, 5_i4]) .select. (selector(double_integer))

            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == -10_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == -2_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 0_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 2_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 10_i4)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_square')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = ([1_i4, 2_i4, 3_i4, 4_i4, 5_i4]) .select. (selector(square_integer))

            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 1_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 4_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 9_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 16_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 25_i4)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_real')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = ([1.0_r8, 2.5_r8, 3.0_r8]) .select. (selector(double_real))

            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 2.0_r8)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 5.0_r8)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 6.0_r8)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_integer_to_real')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = ([1_i4, 2_i4, 3_i4]) .select. (selector(integer_to_real))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 1.0_r8)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 2.0_r8)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 3.0_r8)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_real_to_integer')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = ([1.2_r8, 2.8_r8, 3.1_r8]) .select. (selector(real_to_integer))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 1_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 2_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 3_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_string')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = (['apple   ', 'banana  ', 'orange  ']) .select. (selector(string_length))

            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 5_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 6_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 6_i4)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_string_transform')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = (['apple   ', 'banana  ', 'orange  ']) .select. (selector(first_character))

            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (character(*))
                EXPECT_STREQ(value, 'a')
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (character(*))
                EXPECT_STREQ(value, 'b')
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (character(*))
                EXPECT_STREQ(value, 'o')
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_preserves_order')
            integer(i4) :: values(7)
            integer(i4) :: expected(7)
            class(iterable), allocatable :: source
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it
            integer :: i

            values = [6_i4, 1_i4, 8_i4, 3_i4, 10_i4, 5_i4, 12_i4]
            expected = [12_i4, 2_i4, 16_i4, 6_i4, 20_i4, 10_i4, 24_i4]

            source = array(values)
            query = (source) .select. (selector(double_integer))
            it = query%get_iterator()

            do i = 1, 7
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_TRUE(value == expected(i))
                class default
                    EXPECT_TRUE(.false.)
                end select
            end do

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_from_iterable')
            class(iterable), allocatable :: source
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            source = array([1_i4, 2_i4, 3_i4, 4_i4])
            query = (source) .select. (selector(square_integer))

            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 1_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 4_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 9_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 16_i4)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_query_is_iterable')
            class(iterable), allocatable :: query
            class(iterable), allocatable :: second
            class(iterator), allocatable :: it

            query = ([1_i4, 2_i4, 3_i4]) .select. (selector(double_integer))

            second = query
            it = second%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 2_i4)
            end select

        END_TEST


        TEST('test_select_multiple_passes')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = ([1_i4, 2_i4, 3_i4]) .select. (selector(double_integer))

            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 2_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 4_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 6_i4)
            end select

            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 2_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 4_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 6_i4)
            end select

        END_TEST


        TEST('test_select_chained')
            class(iterable), allocatable :: query
            class(iterable), allocatable :: query2
            class(iterator), allocatable :: it

            query = ([1_i4, 2_i4, 3_i4, 4_i4]) .select. (selector(double_integer))

            query2 = (query) .select. (selector(double_integer))

            it = query2%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 4_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 8_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 12_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 16_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_chained_type_change')
            class(iterable), allocatable :: query
            class(iterable), allocatable :: query2
            class(iterator), allocatable :: it

            query = ([1_i4, 2_i4, 3_i4]) .select. (selector(integer_to_real))

            query2 = (query) .select. (selector(double_real))

            it = query2%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 2.0_r8)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 4.0_r8)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 6.0_r8)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_array_temporary')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            ! The array expression itself is a temporary.  The query
            ! must therefore own the array adapter.
            query = ([10_i4, 20_i4, 30_i4]) .select. (selector(double_integer))

            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 20_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 40_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 60_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST


        TEST('test_select_current_changes')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = ([1_i4, 2_i4, 3_i4]) .select. (selector(double_integer))
            it = query%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 2_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 4_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 6_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST
    end block
END_TESTPROGRAM
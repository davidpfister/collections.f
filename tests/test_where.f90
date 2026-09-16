#include <assertion.inc>

TESTPROGRAM(test_where)

    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_iterator, only : iterator
        use collections_iterable, only : iterable
        use collections_query_where
        use collections_query_array
        use test_utils

        TEST('test_array_empty')   
            integer(i4), allocatable :: values(:)
            class(iterable), allocatable :: source
            class(iterator), allocatable :: it

            allocate(values(0))

            source = array(values)
            it = source%get_iterator()

            EXPECT_TRUE(.not. it%move_next())

            call it%reset()

            EXPECT_TRUE(.not. it%move_next())
        END_TEST

        TEST('test_array_single')  
            integer(i4) :: values(1)
            class(iterable), allocatable :: source
            class(iterator), allocatable :: it

            values = [42_i4]
            source = array(values)
            it = source%get_iterator()
            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 42_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
            EXPECT_TRUE(.not. it%move_next())
        END_TEST

        TEST('test_array_order')        
            integer(i4) :: values(5)
            class(iterable), allocatable :: source
            class(iterator), allocatable :: it
            integer(i4) :: expected(5)
            integer :: i

            values = [10_i4, 20_i4, 30_i4, 40_i4, 50_i4]
            expected = values

            source = array(values)
            it = source%get_iterator()

            do i = 1, 5
                EXPECT_TRUE(it%move_next())

                select type (value => it%current)
                type is (integer(i4))
                    EXPECT_EQ(value, expected(i))
                class default
                    EXPECT_TRUE(.false.)
                end select
            end do

            EXPECT_TRUE(.not. it%move_next())

        END_TEST

        TEST('test_array_iterator_reset')
            integer(i4) :: values(3)
            class(iterable), allocatable :: source
            class(iterator), allocatable :: it

            values = [10_i4, 20_i4, 30_i4]

            source = array(values)
            it = source%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 10_i4)
            end select

            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 20_i4)
            end select
            call it%reset()
            EXPECT_TRUE(it%move_next())

            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 10_i4)
            end select

        END_TEST

        TEST('test_array_negative_values')
            integer(i4) :: values(5)
            class(iterable), allocatable :: source
            class(iterator), allocatable :: it

            values = [-5_i4, -1_i4, 0_i4, 1_i4, 5_i4]

            source = array(values)
            it = source%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == -5_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == -1_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 0_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 1_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 5_i4)
            end select

            EXPECT_TRUE(.not. it%move_next())

        END_TEST

        TEST('test_where_all')
            class(iterable), allocatable :: source
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it

            query = ([2_i4, 4_i4, 6_i4, 8_i4, 10_i4]) .where. (predicate(is_even))
            it = query%get_iterator()
        
            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
        
        TEST('test_where_none')
        class(iterable), allocatable :: query
        class(iterator), allocatable :: it
        
        query = ([1_i4, 3_i4, 5_i4, 7_i4, 9_i4]) .where. (predicate(is_even))
        it = query%get_iterator()
        
        EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
        
        TEST('test_where_some')       
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it
            
            query = ([1_i4, 2_i4, 3_i4, 4_i4, 5_i4, 6_i4]) .where. (predicate(is_even))
            it = query%get_iterator()
            
            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 2_i4)
            end select
            
            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select
            
            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 6_i4)
            end select
            
            EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
        
        TEST('test_where_first')       
        class(iterable), allocatable :: query
        class(iterator), allocatable :: it
        
        query = ([2_i4, 4_i4, 5_i4, 7_i4, 9_i4]) .where. (predicate(is_even))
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
        
        EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
        
        TEST('test_where_last')       
        class(iterable), allocatable :: query
        class(iterator), allocatable :: it
        
        query = ([1_i4, 3_i4, 5_i4, 8_i4, 10_i4]) .where. (predicate(is_even))
        it = query%get_iterator()
        
        EXPECT_TRUE(it%move_next())
        EXPECT_TRUE(it%move_next())
        EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
        
        TEST('test_where_empty_source')       
        integer(i4), allocatable :: values(:)
        class(iterable), allocatable :: source
        class(iterable), allocatable :: query
        class(iterator), allocatable :: it
        
        allocate(values(0))
        
        source = array(values)
        query = (source) .where. (predicate(is_even))
        it = query%get_iterator()
        
        EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
        
        TEST('test_where_real')       
        class(iterable), allocatable :: query
        class(iterator), allocatable :: it

        query = ([1.0_r8, 2.5_r8, 3.0_r8, 4.5_r8, 6.0_r8]) .where. (predicate(is_integer_real))
        it = query%get_iterator()
        
        EXPECT_TRUE(it%move_next())
        
        select type (value => it%current)
        type is (real(r8))
            EXPECT_TRUE(value == 1.0_r8)
        end select
        
        EXPECT_TRUE(it%move_next())
        
        select type (value => it%current)
        type is (real(r8))
            EXPECT_TRUE(value == 3.0_r8)
        end select
        
        EXPECT_TRUE(it%move_next())
        
        select type (value => it%current)
        type is (real(r8))
            EXPECT_TRUE(value == 6.0_r8)
        end select
        
        EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
        
        TEST('test_where_string')       
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it
            
            query = (['apple   ', 'banana  ', 'apricot ', 'orange  ', 'avocado ']) .where. (predicate(starts_with_a))
            it = query%get_iterator()
            
            EXPECT_TRUE(it%move_next())
            
            select type (value => it%current)
            type is (character(*))
                EXPECT_STREQ(value, 'apple')
            end select
            
            EXPECT_TRUE(it%move_next())
            
            select type (value => it%current)
            type is (character(*))
                EXPECT_STREQ(value, 'apricot')
            end select
            
            EXPECT_TRUE(it%move_next())
            
            select type (value => it%current)
            type is (character(*))
                EXPECT_STREQ(value, 'avocado')
            end select
            
            EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
        
        TEST('test_where_mixed_predicate')       
        class(iterable), allocatable :: query
        class(iterator), allocatable :: it
        
        query = ([1_i4, 10_i4, 2_i4, 20_i4, 3_i4, 30_i4, 4_i4]) .where. (predicate(greater_than_ten))
        it = query%get_iterator()
        
        EXPECT_TRUE(it%move_next())
        
        select type (value => it%current)
        type is (integer(i4))
            EXPECT_TRUE(value == 20_i4)
        end select
        
        EXPECT_TRUE(it%move_next())
        
        select type (value => it%current)
        type is (integer(i4))
            EXPECT_TRUE(value == 30_i4)
        end select
        
        EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
        
        TEST('test_where_preserves_order')       
        integer(i4) :: values(7)
        integer(i4) :: expected(4)
        class(iterable), allocatable :: source
        class(iterable), allocatable :: query
        class(iterator), allocatable :: it
        integer :: i
        
        values = [6_i4, 1_i4, 8_i4, 3_i4, 10_i4, 5_i4, 12_i4]
        expected = [6_i4, 8_i4, 10_i4, 12_i4]
        
        source = array(values)
        query = (source) .where. (predicate(is_even))
        it = query%get_iterator()
        
        do i = 1, 4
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
        
        TEST('test_where_from_iterable')       
        class(iterable), allocatable :: query
        class(iterator), allocatable :: it

        query = ([1_i4, 2_i4, 3_i4, 4_i4, 5_i4]) .where. (predicate(is_even))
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
        
        EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
        
        TEST('test_where_query_is_iterable')       
        class(iterable), allocatable :: query
        class(iterable), allocatable :: second
        class(iterator), allocatable :: it
        
        query = ([1_i4, 2_i4, 3_i4, 4_i4, 5_i4]) .where. (predicate(is_even))
        
        ! The important property here is that the result can itself
        ! participate anywhere an iterable is expected.
        second = query
        it = second%get_iterator()
        
        EXPECT_TRUE(it%move_next())
        
        select type (value => it%current)
        type is (integer(i4))
            EXPECT_TRUE(value == 2_i4)
        end select
        
        END_TEST
        
        TEST('test_where_iterator_reset')
        class(iterable), allocatable :: query
        class(iterator), allocatable :: it
        
        query = ([1_i4, 2_i4, 3_i4, 4_i4, 5_i4]) .where. (predicate(is_even))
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
        
        call it%reset()
        
        EXPECT_TRUE(it%move_next())
        
        select type (value => it%current)
        type is (integer(i4))
            EXPECT_TRUE(value == 2_i4)
        end select
        
        END_TEST
        
        TEST('test_where_multiple_passes')
            class(iterable), allocatable :: query
            class(iterator), allocatable :: it
            
            query = ([1_i4, 2_i4, 3_i4, 4_i4, 5_i4]) .where. (predicate(is_even))
            
            it = query%get_iterator()
            
            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 2_i4)
            end select
            
            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select
            
            EXPECT_TRUE(.not. it%move_next())
            
            ! A new iterator must start from the beginning.
            it = query%get_iterator()
            
            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 2_i4)
            end select
            
            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 4_i4)
            end select
            
            EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
        
        TEST('test_where_chained')
            class(iterable), allocatable :: query
            class(iterable), allocatable :: query2
            class(iterator), allocatable :: it
            
            ! First query: even values.
            query = ([1_i4, 2_i4, 3_i4, 4_i4, 5_i4, 6_i4, 7_i4, 8_i4]) .where. (predicate(is_even))
            
            ! Second query: values greater than four.
            query2 = (query) .where. (predicate(greater_than_four))
            
            it = query2%get_iterator()
            
            EXPECT_TRUE(it%move_next())
            
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 6_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
            
            EXPECT_TRUE(it%move_next())
            
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_EQ(value, 8_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
            
            EXPECT_TRUE(.not. it%move_next())
        
        END_TEST
    end block
END_TESTPROGRAM

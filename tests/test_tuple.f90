#include <assertion.inc>

TESTPROGRAM(test_tuple)
    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_tuple, only: tuple, size
        use test_utils

        TEST('test_tuple_create')
            type(tuple) :: t

            t = tuple(1, 3.5)

            EXPECT_EQ(size(t), 2)
        END_TEST
        
        TEST('test_tuple_mix')
            type(tuple) :: t
            integer :: i 
            
            t = tuple(1, 'foo', test_object(5), 'bar', 4.2)

            EXPECT_EQ(size(t), 5)
            do i = 1, 5
                select case(i)
                case(1)
                    select type(v => t%get(i))
                    type is (integer)
                        EXPECT_EQ(v, 1)
                    end select
                case(2)
                    select type(v => t%get(i))
                    type is (character(*))
                        EXPECT_EQ(v, 'foo')
                    end select
                case(3)
                    select type(v => t%get(i))
                    type is (test_object)
                        EXPECT_EQ(v%value, 5)
                    end select
                case(4)
                    select type(v => t%get(i))
                    type is (character(*))
                        EXPECT_EQ(v, 'bar')
                    end select
                case(5)
                    select type(v => t%get(i))
                    type is (real)
                        EXPECT_EQ(v, 4.2)
                    end select
                end select
            end do
        END_TEST
        
        TEST('test_tuple_to_string')
            type(tuple) :: t
            character(:), allocatable :: str
            
            t = tuple(1, 'foo', test_object(5), 'bar', 4.2)

            EXPECT_EQ(size(t), 5)
            
            str = t%to_string()
            EXPECT_STREQ(str, '{1, foo, 5, bar, 0.420000E+01}')
        END_TEST
        
        TEST('test_tuple_to_string_with_unknown')
            type(tuple) :: t
            character(:), allocatable :: str
            
            t = tuple(1, 'foo', test_dummy(), 'bar', 4.2)

            EXPECT_EQ(size(t), 5)
            
            str = t%to_string()
            EXPECT_STREQ(str, '{1, foo, ?, bar, 0.420000E+01}')
        END_TEST
        
        TEST('test_tuple_with_array')
            type(tuple) :: t
            
            t = tuple([1,2,3], [4,5,6])

            EXPECT_EQ(size(t), 2)
        END_TEST
    end block
END_TESTPROGRAM
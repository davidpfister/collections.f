#include <assertion.inc>
#include <macro.inc>
#define list(x) type(MACRO_CAT2(list_,x)) 

TESTPROGRAM(test_list)
    
    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_list
        use collections_object
        use test_utils

        TEST('test_int4_add')        
            list(int32) :: l

            call l%add(10_i4)
            call l%add(20_i4)
            call l%add(30_i4)

            EXPECT_TRUE(l%size() == 3)
        END_TEST

        TEST('test_int4_size')    
            list(int32) :: l

            EXPECT_TRUE(l%size() == 0)
            EXPECT_TRUE(l%is_empty())

            call l%add(1_i4)

            EXPECT_TRUE(l%size() == 1)
            EXPECT_TRUE(.not. l%is_empty())
        END_TEST

        TEST('test_int4_get')    
            list(int32) :: l
            integer(i4) :: value

            call l%add(42_i4)

            value = l%get(1)

            EXPECT_TRUE(value == 42_i4)
        END_TEST

        TEST('test_int4_at')    
            list(int32), target :: l
            integer(i4), pointer :: value

            call l%add(42_i4)

            value => l%at(1)

            EXPECT_TRUE(associated(value))
            EXPECT_TRUE(value == 42_i4)
        END_TEST

        TEST('test_int4_set')        
            list(int32) :: l

            call l%add(10_i4)
            call l%set(1, 99_i4)

            EXPECT_TRUE(l%get(1) == 99_i4)
        END_TEST

        TEST('test_int4_insert')        
            list(int32) :: l

            call l%add(1_i4)
            call l%add(3_i4)
            call l%insert(2, 2_i4)

            EXPECT_TRUE(l%size() == 3)
            EXPECT_TRUE(l%get(1) == 1_i4)
            EXPECT_TRUE(l%get(2) == 2_i4)
            EXPECT_TRUE(l%get(3) == 3_i4)
        END_TEST

        TEST('test_int4_remove')        
            list(int32) :: l

            call l%add(1_i4)
            call l%add(2_i4)
            call l%add(3_i4)

            call l%remove(2_i4)

            EXPECT_TRUE(l%size() == 2)
            EXPECT_TRUE(l%get(1) == 1_i4)
            EXPECT_TRUE(l%get(2) == 3_i4)
            EXPECT_TRUE(.not. l%contains(2_i4))
        END_TEST

        TEST('test_int4_remove_at')        
            list(int32) :: l

            call l%add(10_i4)
            call l%add(20_i4)
            call l%add(30_i4)

            call l%remove_at(2)

            EXPECT_TRUE(l%size() == 2)
            EXPECT_TRUE(l%get(2) == 30_i4)
        END_TEST

        TEST('test_int4_clear')        
            list(int32) :: l

            call l%add(1_i4)
            call l%add(2_i4)
            call l%add(3_i4)

            call l%clear()

            EXPECT_TRUE(l%size() == 0)
            EXPECT_TRUE(l%is_empty())
        END_TEST

        TEST('test_int4_iterator')        
            list(int32) :: l
            class(iterator), allocatable :: it
            integer(i4) :: sum

            call l%add(1_i4)
            call l%add(2_i4)
            call l%add(3_i4)

            it = l%get_iterator()
            
            ! This test is intentionally written against the concrete iterator
            ! constructor once its exact public iterator type is finalized.
            !
            ! For now the intended semantic test is:
            sum = 0_i4

            do while (it%move_next())
                select type(value => it%current)
                type is (integer(i4))
                    sum = sum + value
                end select
            end do

            EXPECT_TRUE(sum == 6_i4)
        END_TEST

        TEST('test_real8')        
            list(real64) :: l

            call l%add(1.25_r8)
            call l%add(2.50_r8)
            call l%add(3.75_r8)

            EXPECT_TRUE(l%size() == 3)
            EXPECT_TRUE(l%get(2) == 2.50_r8)
        END_TEST

        TEST('test_real8_contains')        
            list(real64) :: l

            call l%add(1.0_r8)
            call l%add(2.0_r8)

            EXPECT_TRUE(l%contains(1.0_r8))
            EXPECT_TRUE(.not. l%contains(3.0_r8))
        END_TEST
        
        TEST('test_string')        
            list(string) :: l

            call l%add('Hello')
            call l%add('World')
            call l%add('from Mars!')

            EXPECT_TRUE(l%size() == 3)
            EXPECT_TRUE(l%get(2) == 'World')
        END_TEST

        TEST('test_object_add_get')        
            list(object) :: l
            type(test_object) :: a, b
            class(object), allocatable :: value

            a%value = 10
            b%value = 20

            call l%add(a)
            call l%add(b)

            value = l%get(2)

            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 20)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_object_at')        
            list(object), target :: l
            type(test_object) :: a
            class(object), pointer :: value

            a%value = 123

            call l%add(a)

            value => l%at(1)

            EXPECT_TRUE(associated(value))

            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 123)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_object_remove')        
            list(object) :: l
            type(test_object) :: a, b

            a%value = 10
            b%value = 20

            call l%add(a)
            call l%add(b)

            call l%remove(a)

            EXPECT_TRUE(l%size() == 1)

            select type(value => l%get(1))
            type is(test_object)
                EXPECT_TRUE(value%value == 20)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_any_intrinsic')        
            list(any) :: l
            class(*), allocatable :: value

            call l%add(42_i4)

            value = l%get(1)

            select type(value)
            type is(integer(i4))
                EXPECT_TRUE(value == 42_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_any_mixed')        
            list(any) :: l

            call l%add(42_i4)
            call l%add(3.5_r8)
            call l%add(.true.)
            call l%add('hello')

            EXPECT_TRUE(l%size() == 4)
            EXPECT_TRUE(l%contains(42_i4))
            EXPECT_TRUE(l%contains(3.5_r8))
            EXPECT_TRUE(l%contains(.true.))
            EXPECT_TRUE(l%contains('hello'))
        END_TEST

        TEST('test_any_set')        
            list(any) :: l
            class(*), allocatable :: value

            call l%add(10_i4)
            call l%set(1, 20_i4)

            value = l%get(1)

            select type(value)
            type is(integer(i4))
                EXPECT_TRUE(value == 20_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_any_iterator')        
            list(any), target :: l
            class(*), pointer :: value
            integer(i4) :: sum

            call l%add(1_i4)
            call l%add(2_i4)
            call l%add(3_i4)

            sum = 0_i4

            value => l%at(1)
            select type(value)
            type is(integer(i4))
                sum = sum + value
            end select

            value => l%at(2)
            select type(value)
            type is(integer(i4))
                sum = sum + value
            end select

            value => l%at(3)
            select type(value)
            type is(integer(i4))
                sum = sum + value
            end select

            EXPECT_TRUE(sum == 6_i4)
        END_TEST

        TEST('test_empty_list')        
            list(int32) :: l

            EXPECT_TRUE(l%size() == 0)
            EXPECT_TRUE(l%is_empty())
            EXPECT_TRUE(l%capacity() == 0)
        END_TEST
    end block
END_TESTPROGRAM
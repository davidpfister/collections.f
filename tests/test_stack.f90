#include <macro.inc>
#define stack(x) type(MACRO_CAT2(stack_,x)) 
#include <assertion.inc>

TESTPROGRAM(test_stack)
    
block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_stack
        use collections_object
        use test_utils

        TEST('test_int4_push')
            stack(int32) :: s

            call s%push(10_i4)
            call s%push(20_i4)
            call s%push(30_i4)

            EXPECT_TRUE(s%size() == 3)
        END_TEST

        TEST('test_int4_size')        
            stack(int32) :: s
            integer(i4) :: i

            EXPECT_TRUE(s%size() == 0)

            call s%push(10_i4)
            EXPECT_TRUE(s%size() == 1)

            call s%push(20_i4)
            EXPECT_TRUE(s%size() == 2)

            i = s%pop()
            EXPECT_TRUE(s%size() == 1)

            i = s%pop()
            EXPECT_TRUE(s%size() == 0)
        END_TEST

        TEST('test_int4_peek')        
            stack(int32) :: s

            call s%push(10_i4)
            call s%push(20_i4)
            call s%push(30_i4)

            EXPECT_TRUE(s%peek() == 30_i4)
            EXPECT_TRUE(s%size() == 3)

            EXPECT_TRUE(s%peek() == 30_i4)
            EXPECT_TRUE(s%size() == 3)
        END_TEST

        TEST('test_int4_pop')        
            stack(int32) :: s
            integer(i4) :: value

            call s%push(10_i4)
            call s%push(20_i4)
            call s%push(30_i4)

            value = s%pop()
            EXPECT_TRUE(value == 30_i4)

            value = s%pop()
            EXPECT_TRUE(value == 20_i4)

            value = s%pop()
            EXPECT_TRUE(value == 10_i4)

            EXPECT_TRUE(s%is_empty())
        END_TEST

        TEST('test_int4_lifo')        
            stack(int32) :: s
            integer(i4) :: value

            call s%push(1_i4)
            call s%push(2_i4)
            call s%push(3_i4)
            call s%push(4_i4)
            call s%push(5_i4)

            value = s%pop()
            EXPECT_TRUE(value == 5_i4)

            value = s%pop()
            EXPECT_TRUE(value == 4_i4)

            value = s%pop()
            EXPECT_TRUE(value == 3_i4)

            value = s%pop()
            EXPECT_TRUE(value == 2_i4)

            value = s%pop()
            EXPECT_TRUE(value == 1_i4)
        END_TEST

        TEST('test_int4_clear')        
            stack(int32) :: s

            call s%push(10_i4)
            call s%push(20_i4)
            call s%push(30_i4)

            call s%clear()

            EXPECT_TRUE(s%is_empty())
            EXPECT_TRUE(s%size() == 0)
            EXPECT_TRUE(s%capacity() == 8)
        END_TEST

        TEST('test_int4_capacity')        
            stack(int32) :: s
            integer :: i

            EXPECT_TRUE(s%capacity() == 0)

            call s%push(1_i4)
            EXPECT_TRUE(s%capacity() == 8)

            do i = 2,8
                call s%push(i)
            end do

            EXPECT_TRUE(s%size() == 8)
            EXPECT_TRUE(s%capacity() == 8)

            call s%push(9_i4)

            EXPECT_TRUE(s%size() == 9)
            EXPECT_TRUE(s%capacity() == 16)
        END_TEST

        TEST('test_int4_iterator')        
            stack(int32) :: s
            class(iterator), allocatable :: it
            integer(i4) :: expected

            call s%push(10_i4)
            call s%push(20_i4)
            call s%push(30_i4)

            it = s%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type(value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 30_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type(value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 20_i4)
            end select

            EXPECT_TRUE(it%move_next())
            select type(value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 10_i4)
            end select

            EXPECT_TRUE(.not. it%move_next())
            EXPECT_TRUE(.not. associated(it%current))

            call it%reset()

            EXPECT_TRUE(it%move_next())
            select type(value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == 30_i4)
            end select

            expected = 30_i4
            select type(value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == expected)
            end select
        END_TEST

        TEST('test_real8')        
            stack(real64) :: s

            call s%push(1.25_r8)
            call s%push(2.5_r8)
            call s%push(3.75_r8)

            EXPECT_TRUE(s%size() == 3)
            EXPECT_TRUE(s%peek() == 3.75_r8)
            EXPECT_TRUE(s%pop() == 3.75_r8)
            EXPECT_TRUE(s%pop() == 2.5_r8)
            EXPECT_TRUE(s%pop() == 1.25_r8)
        END_TEST

        TEST('test_real8_iterator')        
            stack(real64) :: s
            class(iterator), allocatable :: it

            call s%push(1.5_r8)
            call s%push(2.5_r8)
            call s%push(3.5_r8)

            it = s%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type(value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 3.5_r8)
            end select

            EXPECT_TRUE(it%move_next())
            select type(value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 2.5_r8)
            end select

            EXPECT_TRUE(it%move_next())
            select type(value => it%current)
            type is (real(r8))
                EXPECT_TRUE(value == 1.5_r8)
            end select

            EXPECT_TRUE(.not. it%move_next())
        END_TEST

        TEST('test_string')        
            stack(string) :: s
            character(:), allocatable :: value

            call s%push('first')
            call s%push('second')
            call s%push('third')

            EXPECT_TRUE(s%size() == 3)
            EXPECT_TRUE(s%peek() == 'third')

            value = s%pop()
            EXPECT_TRUE(value == 'third')

            value = s%pop()
            EXPECT_TRUE(value == 'second')

            value = s%pop()
            EXPECT_TRUE(value == 'first')

            EXPECT_TRUE(s%is_empty())
        END_TEST

        TEST('test_string_iterator')        
            stack(string) :: s
            class(iterator), allocatable :: it

            call s%push('one')
            call s%push('two')
            call s%push('three')

            it = s%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type(value => it%current)
            type is (character(*))
                EXPECT_TRUE(value == 'three')
            end select

            EXPECT_TRUE(it%move_next())
            select type(value => it%current)
            type is (character(*))
                EXPECT_TRUE(value == 'two')
            end select

            EXPECT_TRUE(it%move_next())
            select type(value => it%current)
            type is (character(*))
                EXPECT_TRUE(value == 'one')
            end select

            EXPECT_TRUE(.not. it%move_next())
            EXPECT_TRUE(.not. associated(it%current))
        END_TEST

        TEST('test_object_push_pop')        
            stack(object) :: s
            type(test_object) :: value
            class(object), allocatable :: result

            value = test_object(42)

            call s%push(value)

            EXPECT_TRUE(s%size() == 1)

            allocate(result, source=s%pop())

            select type(result)
            type is(test_object)
                EXPECT_TRUE(result%value == 42)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_object_peek')    
            stack(object) :: s
            type(test_object) :: value
            class(object), allocatable :: result

            value = test_object(123)

            call s%push(value)

            allocate(result, source=s%peek())

            select type(result)
            type is(test_object)
                EXPECT_TRUE(result%value == 123)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(s%size() == 1)
        END_TEST

        TEST('test_object_iterator')     
            stack(object) :: s
            type(test_object) :: first
            type(test_object) :: second
            class(iterator), allocatable :: it

            first = test_object(10)
            second = test_object(20)

            call s%push(first)
            call s%push(second)

            it = s%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type(value => it%current)
            type is(test_object)
                EXPECT_TRUE(value%value == 20)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type(value => it%current)
            type is(test_object)
                EXPECT_TRUE(value%value == 10)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())
        END_TEST

        TEST('test_equatable_push_pop')    
            stack(equatable) :: s
            type(test_object) :: first
            type(test_object) :: second
            class(equatable), allocatable :: value

            first = test_object(10)
            second = test_object(20)

            call s%push(first)
            call s%push(second)

            value = s%pop()

            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 20)
            class default
                EXPECT_TRUE(.false.)
            end select

            value = s%pop()

            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 10)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_equatable_iterator')    
            stack(equatable) :: s
            type(test_object) :: first
            type(test_object) :: second
            class(iterator), allocatable :: it

            first = test_object(10)
            second = test_object(20)

            call s%push(first)
            call s%push(second)

            it = s%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type(value => it%current)
            type is(test_object)
                EXPECT_TRUE(value%value == 20)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type(value => it%current)
            type is(test_object)
                EXPECT_TRUE(value%value == 10)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())
        END_TEST

        TEST('test_any_intrinsic')    
            stack(any) :: s
            class(*), allocatable :: value

            call s%push(42_i4)
            call s%push(3.5_r8)
            call s%push('hello')

            value = s%pop()

            select type(value)
            type is(character(*))
                EXPECT_STREQ(value, 'hello')
            class default
                EXPECT_TRUE(.false.)
            end select
            
            value = s%pop()

            select type(value)
            type is(real(r8))
                EXPECT_EQ(value, 3.5_r8)
            class default
                EXPECT_TRUE(.false.)
            end select

            value = s%pop()

            select type(value)
            type is(integer(i4))
                EXPECT_EQ(value, 42_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_any_mixed')        
            stack(any) :: s
            type(test_object) :: object_value
            class(*), allocatable :: value

            object_value = test_object(99)

            call s%push(10_i4)
            call s%push('test')
            call s%push(object_value)

            value = s%pop()

            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 99)
            class default
                EXPECT_TRUE(.false.)
            end select

            value = s%pop()

            select type(value)
            type is(character(*))
                EXPECT_TRUE(value == 'test')
            class default
                EXPECT_TRUE(.false.)
            end select

            value = s%pop()

            select type(value)
            type is(integer(i4))
                EXPECT_TRUE(value == 10_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_empty_stack')        
            stack(int32) :: s
            class(iterator), allocatable :: it

            EXPECT_TRUE(s%size() == 0)
            EXPECT_TRUE(s%is_empty())
            EXPECT_TRUE(s%capacity() == 0)

            it = s%get_iterator()

            EXPECT_TRUE(.not. it%move_next())
            EXPECT_TRUE(.not. associated(it%current))

            call it%reset()

            EXPECT_TRUE(.not. it%move_next())
            EXPECT_TRUE(.not. associated(it%current))
        END_TEST
    end block
END_TESTPROGRAM
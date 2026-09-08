#include <macro.inc>
#define queue(x) type(MACRO_CAT2(queue_,x)) 
#include <assertion.inc>

TESTPROGRAM(test_queue)

    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_queue
        use collections_object, only : equatable
        use test_utils

        TEST('test_int4_enqueue')
            queue(int32) :: q

            call q%enqueue(10_i4)
            call q%enqueue(20_i4)
            call q%enqueue(30_i4)

            EXPECT_TRUE(q%size() == 3)
            EXPECT_TRUE(.not. q%is_empty())
        END_TEST

        TEST('test_int4_size')    
            queue(int32) :: q
            integer(i4) :: value

            EXPECT_TRUE(q%size() == 0)

            call q%enqueue(10_i4)
            EXPECT_TRUE(q%size() == 1)

            call q%enqueue(20_i4)
            EXPECT_TRUE(q%size() == 2)

            value = q%dequeue()
            EXPECT_TRUE(q%size() == 1)

            value = q%dequeue()
            EXPECT_TRUE(q%size() == 0)
            EXPECT_TRUE(q%is_empty())
        END_TEST

        TEST('test_int4_peek')    
            queue(int32) :: q
            integer(i4) :: value

            call q%enqueue(10_i4)
            call q%enqueue(20_i4)

            value = q%peek()

            EXPECT_TRUE(value == 10_i4)
            EXPECT_TRUE(q%size() == 2)

            value = q%peek()

            EXPECT_TRUE(value == 10_i4)
            EXPECT_TRUE(q%size() == 2)
        END_TEST

        TEST('test_int4_dequeue')    
            queue(int32) :: q
            integer(i4) :: value

            call q%enqueue(10_i4)
            call q%enqueue(20_i4)
            call q%enqueue(30_i4)

            value = q%dequeue()
            EXPECT_TRUE(value == 10_i4)

            value = q%dequeue()
            EXPECT_TRUE(value == 20_i4)

            value = q%dequeue()
            EXPECT_TRUE(value == 30_i4)

            EXPECT_TRUE(q%is_empty())
        END_TEST

        TEST('test_int4_fifo')    
            queue(int32) :: q
            integer(i4) :: value

            call q%enqueue(1_i4)
            call q%enqueue(2_i4)
            call q%enqueue(3_i4)
            call q%enqueue(4_i4)
            call q%enqueue(5_i4)

            value = q%dequeue()
            EXPECT_TRUE(value == 1_i4)

            value = q%dequeue()
            EXPECT_TRUE(value == 2_i4)

            call q%enqueue(6_i4)
            call q%enqueue(7_i4)

            value = q%dequeue()
            EXPECT_TRUE(value == 3_i4)

            value = q%dequeue()
            EXPECT_TRUE(value == 4_i4)

            value = q%dequeue()
            EXPECT_TRUE(value == 5_i4)

            value = q%dequeue()
            EXPECT_TRUE(value == 6_i4)

            value = q%dequeue()
            EXPECT_TRUE(value == 7_i4)

            EXPECT_TRUE(q%is_empty())
        END_TEST

        TEST('test_int4_clear')    
            queue(int32) :: q

            call q%enqueue(10_i4)
            call q%enqueue(20_i4)
            call q%enqueue(30_i4)

            call q%clear()

            EXPECT_TRUE(q%size() == 0)
            EXPECT_TRUE(q%is_empty())

            call q%enqueue(40_i4)

            EXPECT_TRUE(q%size() == 1)
            EXPECT_TRUE(q%peek() == 40_i4)
        END_TEST

        TEST('test_int4_capacity')    
            queue(int32) :: q
            integer :: c

            EXPECT_TRUE(q%capacity() == 0)

            call q%enqueue(10_i4)

            c = q%capacity()

            EXPECT_TRUE(c >= 1)

            do while (q%size() < c)
                call q%enqueue(q%size() + 1_i4)
            end do

            call q%enqueue(100_i4)

            EXPECT_TRUE(q%capacity() > c)

            EXPECT_TRUE(q%size() == c + 1)

        END_TEST

        TEST('test_int4_iterator')    
            queue(int32) :: q
            class(iterator), allocatable :: it
            integer(i4) :: expected

            call q%enqueue(10_i4)
            call q%enqueue(20_i4)
            call q%enqueue(30_i4)

            it = q%get_iterator()

            expected = 10_i4
            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == expected)
            end select

            expected = 20_i4
            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == expected)
            end select
        
            expected = 30_i4
            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (integer(i4))
                EXPECT_TRUE(value == expected)
            end select

            EXPECT_TRUE(.not. it%move_next())
        END_TEST

        TEST('test_real8')    
            queue(real64) :: q
            real(r8) :: value

            call q%enqueue(1.25_r8)
            call q%enqueue(2.5_r8)
            call q%enqueue(3.75_r8)

            value = q%dequeue()
            EXPECT_TRUE(value == 1.25_r8)

            value = q%peek()
            EXPECT_TRUE(value == 2.5_r8)

            EXPECT_TRUE(q%size() == 2)
        END_TEST

        TEST('test_real8_fifo')    
            queue(real64) :: q
            real(r8) :: value

            call q%enqueue(10.5_r8)
            call q%enqueue(20.5_r8)
            call q%enqueue(30.5_r8)

            value = q%dequeue()
            EXPECT_TRUE(value == 10.5_r8)

            call q%enqueue(40.5_r8)

            value = q%dequeue()
            EXPECT_TRUE(value == 20.5_r8)

            value = q%dequeue()
            EXPECT_TRUE(value == 30.5_r8)

            value = q%dequeue()
            EXPECT_TRUE(value == 40.5_r8)

            EXPECT_TRUE(q%is_empty())
        END_TEST

        TEST('test_string')    
            queue(string) :: q
            character(:), allocatable :: value

            call q%enqueue('first')
            call q%enqueue('second')
            call q%enqueue('third')

            value = q%peek()
            EXPECT_TRUE(value == 'first')

            value = q%dequeue()
            EXPECT_TRUE(value == 'first')

            value = q%dequeue()
            EXPECT_TRUE(value == 'second')

            value = q%dequeue()
            EXPECT_TRUE(value == 'third')

            EXPECT_TRUE(q%is_empty())
        END_TEST

        TEST('test_string_iterator')    
            queue(string) :: q
            class(iterator), allocatable :: it

            call q%enqueue('one')
            call q%enqueue('two')
            call q%enqueue('three')

            it = q%get_iterator()

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (character(*))
                EXPECT_TRUE(value == 'one')
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (character(*))
                EXPECT_TRUE(value == 'two')
            end select

            EXPECT_TRUE(it%move_next())
            select type (value => it%current)
            type is (character(*))
                EXPECT_TRUE(value == 'three')
            end select

            EXPECT_TRUE(.not. it%move_next())
        END_TEST

        TEST('test_object_enqueue_dequeue')    
            queue(object) :: q
            type(test_object) :: input
            class(object), allocatable :: value

            input%value = 42

            call q%enqueue(input)

            value = q%dequeue()

            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 42)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(q%is_empty())
        END_TEST

        TEST('test_object_peek')    
            queue(object) :: q
            type(test_object) :: input
            class(object), allocatable :: value

            input%value = 123

            call q%enqueue(input)

            value = q%peek()

            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 123)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(q%size() == 1)
        END_TEST

        TEST('test_object_iterator')    
            queue(object) :: q
            class(iterator), allocatable :: it
            type(test_object) :: a
            type(test_object) :: b

            a%value = 10
            b%value = 20

            call q%enqueue(a)
            call q%enqueue(b)

            it = q%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type(value => it%current)
            type is(test_object)
                EXPECT_TRUE(value%value == 10)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type(value => it%current)
            type is(test_object)
                EXPECT_TRUE(value%value == 20)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())
        END_TEST

        TEST('test_equatable_enqueue_dequeue')
            queue(equatable) :: q
            type(test_object) :: a
            type(test_object) :: b
            class(equatable), allocatable :: value

            a%value = 10
            b%value = 20

            call q%enqueue(a)
            call q%enqueue(b)

            value = q%dequeue()

            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 10)
            class default
                EXPECT_TRUE(.false.)
            end select

            value = q%dequeue()

            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 20)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(q%is_empty())
        END_TEST

        TEST('test_equatable_iterator')    
            queue(equatable) :: q
            class(iterator), allocatable :: it
            type(test_object) :: a
            type(test_object) :: b

            a%value = 100
            b%value = 200

            call q%enqueue(a)
            call q%enqueue(b)

            it = q%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type(value => it%current)
            type is(test_object)
                EXPECT_TRUE(value%value == 100)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type(value => it%current)
            type is(test_object)
                EXPECT_TRUE(value%value == 200)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())
        END_TEST

        TEST('test_any_intrinsic')    
            queue(any) :: q
            class(*), allocatable :: value
            logical :: res

            call q%enqueue(10_i4)
            call q%enqueue(20_i4)
            call q%enqueue(30_i4)

            value = q%dequeue()

            select type(value)
            type is(integer(i4))
                res = value == 10_i4
            class default
                res = .false.
            end select

            EXPECT_TRUE(res)

            value = q%dequeue()

            select type(value)
            type is(integer(i4))
                res = value == 20_i4
            class default
                res = .false.
            end select

            EXPECT_TRUE(res)
        END_TEST

        TEST('test_any_mixed')    
            queue(any) :: q
            class(*), allocatable :: value
            logical :: res

            call q%enqueue(42_i4)
            call q%enqueue(3.5_r8)
            call q%enqueue('hello')

            value = q%dequeue()

            select type(value)
            type is(integer(i4))
                res = (value == 42_i4)
            class default
                res = .false.
            end select

            EXPECT_TRUE(res)

            value = q%dequeue()

            select type(value)
            type is(real(r8))
                res = (value == 3.5_r8)
            class default
                res = .false.
            end select

            EXPECT_TRUE(res)

            value = q%dequeue()

            select type(value)
            type is(character(*))
                res = (value == 'hello')
            class default
                res = .false.
            end select
            EXPECT_TRUE(res)
            EXPECT_TRUE(q%is_empty())
        END_TEST

        TEST('test_any_iterator')    
            queue(any) :: q
            class(iterator), allocatable :: it

            call q%enqueue(10_i4)
            call q%enqueue('hello')
            call q%enqueue(20_i4)

            it = q%get_iterator()

            EXPECT_TRUE(it%move_next())

            select type(value => it%current)
            type is(integer(i4))
                EXPECT_TRUE(value == 10_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type(value => it%current)
            type is(character(*))
                EXPECT_TRUE(value == 'hello')
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(it%move_next())

            select type(value => it%current)
            type is(integer(i4))
                EXPECT_TRUE(value == 20_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(.not. it%move_next())
        END_TEST

        TEST('test_empty_queue')    
            queue(int32) :: q
            class(iterator), allocatable :: it

            EXPECT_TRUE(q%size() == 0)
            EXPECT_TRUE(q%is_empty())
            EXPECT_TRUE(q%capacity() == 0)

            it = q%get_iterator()

            EXPECT_TRUE(.not. it%move_next())

            call it%reset()

            EXPECT_TRUE(.not. it%move_next())

            call q%clear()

            EXPECT_TRUE(q%size() == 0)
            EXPECT_TRUE(q%is_empty())
        END_TEST
    end block
END_TESTPROGRAM
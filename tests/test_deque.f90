#include <macro.inc>
#define deque(x) type(MACRO_CAT2(deque_,x)) 
#include <assertion.inc>

TESTPROGRAM(test_deque)

    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_deque
        use test_utils
        use collections_object

        TEST('test_int4_push_front')
            deque(int32) :: d

            call d%push_front(10_i4)
            call d%push_front(20_i4)
            call d%push_front(30_i4)

            EXPECT_TRUE(d%size() == 3)
            EXPECT_TRUE(d%pop_front() == 30_i4)
            EXPECT_TRUE(d%pop_front() == 20_i4)
            EXPECT_TRUE(d%pop_front() == 10_i4)
        END_TEST

        TEST('test_int4_push_back')        
            deque(int32) :: d

            call d%push_back(10_i4)
            call d%push_back(20_i4)
            call d%push_back(30_i4)

            EXPECT_TRUE(d%size() == 3)
            EXPECT_TRUE(d%pop_front() == 10_i4)
            EXPECT_TRUE(d%pop_front() == 20_i4)
            EXPECT_TRUE(d%pop_front() == 30_i4)
        END_TEST

        TEST('test_int4_pop_front')       
            deque(int32) :: d

            call d%push_back(10_i4)
            call d%push_back(20_i4)
            call d%push_back(30_i4)

            EXPECT_TRUE(d%pop_front() == 10_i4)
            EXPECT_TRUE(d%pop_front() == 20_i4)
            EXPECT_TRUE(d%pop_front() == 30_i4)
            EXPECT_TRUE(d%is_empty())
        END_TEST

        TEST('test_int4_pop_back')        
            deque(int32) :: d

            call d%push_back(10_i4)
            call d%push_back(20_i4)
            call d%push_back(30_i4)

            EXPECT_TRUE(d%pop_back() == 30_i4)
            EXPECT_TRUE(d%pop_back() == 20_i4)
            EXPECT_TRUE(d%pop_back() == 10_i4)
            EXPECT_TRUE(d%is_empty())
        END_TEST

        TEST('test_int4_peek_front')        
            deque(int32) :: d

            call d%push_back(10_i4)
            call d%push_back(20_i4)
            call d%push_back(30_i4)

            EXPECT_TRUE(d%peek_front() == 10_i4)
            EXPECT_TRUE(d%size() == 3)
            EXPECT_TRUE(d%peek_front() == 10_i4)
        END_TEST

        TEST('test_int4_peek_back')       
            deque(int32) :: d

            call d%push_back(10_i4)
            call d%push_back(20_i4)
            call d%push_back(30_i4)

            EXPECT_TRUE(d%peek_back() == 30_i4)
            EXPECT_TRUE(d%size() == 3)
            EXPECT_TRUE(d%peek_back() == 30_i4)
        END_TEST

        TEST('test_int4_size')        
            deque(int32) :: d
            integer(i4) :: value

            EXPECT_TRUE(d%size() == 0)

            call d%push_back(10_i4)
            EXPECT_TRUE(d%size() == 1)

            call d%push_front(20_i4)
            EXPECT_TRUE(d%size() == 2)

            value = d%pop_back()
            EXPECT_TRUE(d%size() == 1)

            value = d%pop_front()
            EXPECT_TRUE(d%size() == 0)
        END_TEST

        TEST('test_int4_is_empty')        
            deque(int32) :: d
            integer(i4) :: value

            EXPECT_TRUE(d%is_empty())

            call d%push_back(10_i4)
            EXPECT_FALSE(d%is_empty())

            value = d%pop_front()
            EXPECT_TRUE(d%is_empty())
        END_TEST

        TEST('test_int4_capacity')        
            deque(int32) :: d
            integer :: c

            EXPECT_TRUE(d%capacity() == 0)

            call d%push_back(10_i4)
            c = d%capacity()

            EXPECT_TRUE(c >= 1)
            EXPECT_TRUE(d%size() == 1)
        END_TEST

        TEST('test_int4_clear')        
            deque(int32) :: d

            call d%push_back(10_i4)
            call d%push_back(20_i4)
            call d%push_front(30_i4)

            call d%clear()

            EXPECT_TRUE(d%size() == 0)
            EXPECT_TRUE(d%is_empty())
        END_TEST

        TEST('test_real8')        
            deque(real64) :: d

            call d%push_back(1.5_r8)
            call d%push_front(2.5_r8)
            call d%push_back(3.5_r8)

            EXPECT_TRUE(d%peek_front() == 2.5_r8)
            EXPECT_TRUE(d%peek_back() == 3.5_r8)
            EXPECT_TRUE(d%pop_front() == 2.5_r8)
            EXPECT_TRUE(d%pop_back() == 3.5_r8)
            EXPECT_TRUE(d%pop_front() == 1.5_r8)
        END_TEST

        TEST('test_real8_order')        
            deque(real64) :: d

            call d%push_back(1.0_r8)
            call d%push_front(0.0_r8)
            call d%push_back(2.0_r8)
            call d%push_front(-1.0_r8)

            EXPECT_TRUE(d%pop_front() == -1.0_r8)
            EXPECT_TRUE(d%pop_front() == 0.0_r8)
            EXPECT_TRUE(d%pop_front() == 1.0_r8)
            EXPECT_TRUE(d%pop_front() == 2.0_r8)
        END_TEST

        TEST('test_string')        
            deque(string) :: d
            character(:), allocatable :: value

            call d%push_back("one")
            call d%push_front("zero")
            call d%push_back("two")

            value = d%pop_front()
            EXPECT_TRUE(value == "zero")

            value = d%pop_back()
            EXPECT_TRUE(value == "two")

            value = d%peek_front()
            EXPECT_TRUE(value == "one")

            EXPECT_TRUE(d%size() == 1)
        END_TEST

        TEST('test_object_push_pop')
            deque(object) :: d
            type(test_object) :: a, b
            class(object), allocatable :: value

            a%value = 10_i4
            b%value = 20_i4

            call d%push_back(a)
            call d%push_front(b)

            value = d%pop_front()
            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 20_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            value = d%pop_back()
            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 10_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_object_peek')
            deque(object) :: d
            type(test_object) :: a
            class(object), allocatable :: value

            a%value = 42_i4

            call d%push_back(a)

            value = d%peek_front()

            select type(value)
            type is(test_object)
                EXPECT_TRUE(value%value == 42_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            EXPECT_TRUE(d%size() == 1)
        END_TEST

        TEST('test_any_intrinsic')        
            deque(any) :: d
            class(*), allocatable :: value

            call d%push_back(10_i4)
            call d%push_back(20_i4)

            value = d%pop_front()

            select type(value)
            type is(integer(i4))
                EXPECT_TRUE(value == 10_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            value = d%pop_back()

            select type(value)
            type is(integer(i4))
                EXPECT_TRUE(value == 20_i4)
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_any_mixed')        
            deque(any) :: d
            class(*), allocatable :: value

            call d%push_back(10_i4)
            call d%push_back("hello")
            call d%push_front(2.5_r8)

            value = d%pop_front()
            select type(value)
            type is(real(r8))
                EXPECT_TRUE(value == 2.5_r8)
            class default
                EXPECT_TRUE(.false.)
            end select

            value = d%pop_front()
            select type(value)
            type is(integer(i4))
                EXPECT_TRUE(value == 10_i4)
            class default
                EXPECT_TRUE(.false.)
            end select

            value = d%pop_back()
            select type(value)
            type is(character(*))
                EXPECT_TRUE(value == "hello")
            class default
                EXPECT_TRUE(.false.)
            end select
        END_TEST

        TEST('test_any_clear')        
            deque(any) :: d

            call d%push_back(10_i4)
            call d%push_back("hello")
            call d%push_front(2.5_r8)

            call d%clear()

            EXPECT_TRUE(d%size() == 0)
            EXPECT_TRUE(d%is_empty())
        END_TEST

        TEST('test_any_iterator')        
            deque(any) :: d
            class(iterator), allocatable :: it
            integer :: count

            call d%push_back(10_i4)
            call d%push_back(20_i4)
            call d%push_back(30_i4)

            it = d%get_iterator()

            count = 0
            do while (it%move_next())
                count = count + 1
            end do

            EXPECT_TRUE(count == 3)
        END_TEST

        TEST('test_empty_deque')        
            deque(int32) :: d

            EXPECT_TRUE(d%size() == 0)
            EXPECT_TRUE(d%is_empty())
            EXPECT_TRUE(d%capacity() == 0)
        END_TEST
    end block
END_TESTPROGRAM
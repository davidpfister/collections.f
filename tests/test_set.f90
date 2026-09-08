#include <macro.inc>
#define set(x) type(MACRO_CAT2(set_,x)) 
#include <assertion.inc>

TESTPROGRAM(test_set)
    
    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_set
        use collections_object
        use test_utils

        TEST('test_set_int8_basic')
            set(int8) :: s

            EXPECT_TRUE(s%is_empty())
            EXPECT_EQ(s%size(), 0)
            EXPECT_EQ(s%capacity(), 0)

            call s%add(10_i1)
            call s%add(20_i1)
            call s%add(30_i1)

            EXPECT_EQ(s%size(), 3)
            EXPECT_FALSE(s%is_empty())
            EXPECT_TRUE(s%contains(10_i1))
            EXPECT_TRUE(s%contains(20_i1))
            EXPECT_TRUE(s%contains(30_i1))
            EXPECT_FALSE(s%contains(40_i1))
        END_TEST

        TEST('test_set_int8_duplicates')        
            set(int8) :: s

            call s%add(42_i1)
            call s%add(42_i1)

            EXPECT_EQ(s%size(), 1)
            EXPECT_TRUE(s%contains(42_i1))
        END_TEST

        TEST('test_set_int8_remove')        
            set(int8) :: s

            call s%add(10_i1)
            call s%add(20_i1)
            call s%add(30_i1)

            call s%remove(20_i1)

            EXPECT_EQ(s%size(), 2)
            EXPECT_TRUE(s%contains(10_i1))
            EXPECT_FALSE(s%contains(20_i1))
            EXPECT_TRUE(s%contains(30_i1))

            call s%remove(20_i1)
            EXPECT_EQ(s%size(), 2)
        END_TEST

        TEST('test_set_int8_remove_first_and_last')        
            set(int8) :: s

            call s%add(1_i1)
            call s%add(2_i1)
            call s%add(3_i1)

            call s%remove(1_i1)
            EXPECT_EQ(s%size(), 2)

            call s%remove(3_i1)
            EXPECT_EQ(s%size(), 1)

            EXPECT_TRUE(s%contains(2_i1))
            EXPECT_FALSE(s%contains(1_i1))
            EXPECT_FALSE(s%contains(3_i1))
        END_TEST

        TEST('test_set_int8_clear')        
            set(int8) :: s

            call s%add(1_i1)
            call s%add(2_i1)
            call s%add(3_i1)

            call s%clear()

            EXPECT_TRUE(s%is_empty())
            EXPECT_EQ(s%size(), 0)
            EXPECT_FALSE(s%contains(1_i1))
            EXPECT_FALSE(s%contains(2_i1))
            EXPECT_FALSE(s%contains(3_i1))
        END_TEST

        TEST('test_set_int8_growth')        
            set(int8) :: s
            integer :: i

            do i = 1,100
                call s%add(int(i, i1))
            end do

            EXPECT_EQ(s%size(), 100)
            EXPECT_TRUE(s%capacity() >= 100)

            do i = 1,100
                EXPECT_TRUE(s%contains(int(i, i1)))
            end do
        END_TEST

        TEST('test_set_int8_iterator')        
            set(int8) :: s
            class(iterator), allocatable :: it
            integer :: count

            call s%add(10_i1)
            call s%add(20_i1)
            call s%add(30_i1)

            it = s%get_iterator()

            count = 0

            do while (it%move_next())
                select type(value => it%current)
                type is (integer(i1))
                    count = count + 1
                    EXPECT_TRUE(value == 10_i1 .or. value == 20_i1 .or. value == 30_i1)
                end select
            end do

            EXPECT_EQ(count, 3)
        END_TEST

        TEST('test_set_int8_iterator_reset')        
            set(int8) :: s
            class(iterator), allocatable :: it

            call s%add(1_i1)
            call s%add(2_i1)

            it = s%get_iterator()

            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_FALSE(it%move_next())

            call it%reset()

            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_set_int8_iterator_assignment')        
            set(int8) :: s
            class(iterator), allocatable :: it1
            class(iterator), allocatable :: it2

            call s%add(10_i1)
            call s%add(20_i1)

            it1 = s%get_iterator()

            EXPECT_TRUE(it1%move_next())

            it2 = it1

            EXPECT_TRUE(associated(it2%current))
            select type(v1 => it2%current)
            type is (integer(i1))
                select type (v2 => it1%current)
                type is (integer(i1))
                    EXPECT_EQ(v1, v2)
                end select
            end select
        END_TEST

        TEST('test_set_string_basic')        
            set(string) :: s

            call s%add('hello')
            call s%add('world')

            EXPECT_EQ(s%size(), 2)
            EXPECT_TRUE(s%contains('hello'))
            EXPECT_TRUE(s%contains('world'))
            EXPECT_FALSE(s%contains('fortran'))

            call s%add('hello')
            EXPECT_EQ(s%size(), 2)
        END_TEST

        TEST('test_set_string_remove')        
            set(string) :: s

            call s%add('one')
            call s%add('two')
            call s%add('three')

            call s%remove('two')

            EXPECT_EQ(s%size(), 2)
            EXPECT_TRUE(s%contains('one'))
            EXPECT_FALSE(s%contains('two'))
            EXPECT_TRUE(s%contains('three'))

            call s%remove('two')
            EXPECT_EQ(s%size(), 2)
        END_TEST

        TEST('test_set_string_iterator')        
            set(string) :: s
            class(iterator), allocatable :: it
            integer :: count

            call s%add('alpha')
            call s%add('beta')
            call s%add('gamma')

            it = s%get_iterator()
            count = 0

            do while (it%move_next())
                select type (value => it%current)
                type is (character(*))
                    count = count + 1
                    EXPECT_TRUE(value == 'alpha' .or. value == 'beta'  .or. value == 'gamma')
                end select
            end do

            EXPECT_EQ(count, 3)
        END_TEST

        TEST('test_set_int64')        
            set(int64) :: s

            call s%add(huge(0_i8))
            call s%add(-huge(0_i8))

            EXPECT_EQ(s%size(), 2)
            EXPECT_TRUE(s%contains(huge(0_i8)))
            EXPECT_TRUE(s%contains(-huge(0_i8)))
        END_TEST

        TEST('test_set_real64')        
            set(real64) :: s

            call s%add(1.5_r8)
            call s%add(2.5_r8)
            call s%add(1.5_r8)

            EXPECT_EQ(s%size(), 2)
            EXPECT_TRUE(s%contains(2.5_r8))
        END_TEST

        TEST('test_set_logical')        
            set(logical) :: s

            call s%add(.true.)
            call s%add(.false.)

            EXPECT_EQ(s%size(), 2)
            EXPECT_TRUE(s%contains(.true.))
            EXPECT_TRUE(s%contains(.false.))

            call s%add(.true.)
            call s%add(.false.)
            
            EXPECT_EQ(s%size(), 2)
            EXPECT_TRUE(s%contains(.true.))
            EXPECT_TRUE(s%contains(.false.))
        END_TEST

        TEST('test_set_complex')        
            type(set_complex64) :: s

            call s%add((1.0_r8, 2.0_r8))
            call s%add((3.0_r8, 4.0_r8))

            EXPECT_EQ(s%size(), 2)
            EXPECT_TRUE(s%contains((1.0_r8, 2.0_r8)))
            EXPECT_TRUE(s%contains((3.0_r8, 4.0_r8)))
        END_TEST

        TEST('test_set_equatable')        
            set(equatable) :: s
            class(equatable), allocatable :: a
            class(equatable), allocatable :: b

            ! Replace these with a concrete equatable type from the test suite.
            allocate(test_object :: a)
            allocate(test_object :: b)

            select type(a)
            type is(test_object)
                a%value = 10
            end select

            select type(b)
            type is(test_object)
                b%value = 20
            end select

            call s%add(a)
            call s%add(b)
            EXPECT_EQ(s%size(), 2)

            EXPECT_TRUE(s%contains(a))
            EXPECT_TRUE(s%contains(b))

            call s%add(a)
            
            EXPECT_EQ(s%size(), 2)
        END_TEST

        TEST('test_set_object')        
            set(object) :: s
            class(object), allocatable :: a
            class(object), allocatable :: b

            allocate(test_object :: a)
            allocate(test_object :: b)

            select type(a)
            type is(test_object)
                a%value = 10
            end select

            select type(b)
            type is(test_object)
                b%value = 20
            end select

            call s%add(a)
            call s%add(b)

            EXPECT_EQ(s%size(), 2)
            EXPECT_TRUE(s%contains(a))
            EXPECT_TRUE(s%contains(b))
        END_TEST

        TEST('test_set_object_iterator')        
            set(object) :: s
            class(iterator), allocatable :: it
            class(object), pointer :: value
            integer :: count

            call s%add(test_object(1))
            call s%add(test_object(2))
            call s%add(test_object(3))

            it = s%get_iterator()

            count = 0
            do while (it%move_next())
                select type(value => it%current)
                class is (object)
                    count = count + 1
                end select
            end do

            EXPECT_EQ(count, 3)
        END_TEST

        TEST('test_set_any')        
            set(any) :: s

            call s%add(10_i4)
            call s%add(20_i4)
            call s%add('hello')
            call s%add(.true.)

            EXPECT_EQ(s%size(), 4)

            EXPECT_TRUE(s%contains(10_i4))
            EXPECT_TRUE(s%contains(20_i4))
            EXPECT_TRUE(s%contains('hello'))
            EXPECT_TRUE(s%contains(.true.))

            EXPECT_FALSE(s%contains(10_i8))
            EXPECT_FALSE(s%contains('world'))
        END_TEST

        TEST('test_set_any_remove')        
            set(any) :: s

            call s%add(10_i4)
            call s%add('hello')
            call s%add(.true.)

            call s%remove('hello')
            EXPECT_EQ(s%size(), 2)

            EXPECT_TRUE(s%contains(10_i4))
            EXPECT_TRUE(s%contains(.true.))
            EXPECT_FALSE(s%contains('hello'))

            call s%remove('hello')
            EXPECT_EQ(s%size(), 2)
        END_TEST
    end block
END_TESTPROGRAM
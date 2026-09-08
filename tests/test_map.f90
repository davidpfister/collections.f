#include <macro.inc>
#define map(k,v) type(MACRO_CAT4(map_,k,_,v))
#include <assertion.inc>

TESTPROGRAM(test_map)

    block
        use, intrinsic :: iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, int8 => int64, &
                                                 r4 => real32, r8 => real64, r16 => real128
        use collections_map
        use collections_object
        use test_utils

        TEST('test_map_int8_string_basic')
            map(int8,string) :: m
            character(:), allocatable :: value

            EXPECT_TRUE(m%is_empty())
            EXPECT_EQ(m%size(), 0)
            EXPECT_EQ(m%capacity(), 0)

            call m%add(10_i1, 'ten')
            call m%add(20_i1, 'twenty')
            call m%add(30_i1, 'thirty')

            EXPECT_EQ(m%size(), 3)
            EXPECT_FALSE(m%is_empty())

            EXPECT_TRUE(m%contains(10_i1))
            EXPECT_TRUE(m%contains(20_i1))
            EXPECT_TRUE(m%contains(30_i1))
            EXPECT_FALSE(m%contains(40_i1))

            value = m%get(20_i1)
            EXPECT_TRUE(allocated(value))
            EXPECT_EQ(value, 'twenty')
        END_TEST

        TEST('test_map_int8_string_replace')       
            map(int8,string) :: m
            character(:), allocatable :: value

            call m%add(42_i1, 'first')
            call m%add(42_i1, 'second')

            EXPECT_EQ(m%size(), 1)

            value = m%get(42_i1)
            EXPECT_TRUE(allocated(value))
            EXPECT_EQ(value, 'second')
        END_TEST

        TEST('test_map_int8_string_missing')
            map(int8,string) :: m
            character(:), pointer :: value

            call m%add(10_i1, 'ten')

            value => m%find(20_i1)

            EXPECT_FALSE(associated(value))
            EXPECT_FALSE(m%contains(20_i1))
        END_TEST

        TEST('test_map_int8_string_remove')       
            map(int8,string) :: m
            character(:), pointer :: value

            call m%add(10_i1, 'ten')
            call m%add(20_i1, 'twenty')
            call m%add(30_i1, 'thirty')

            call m%remove(20_i1)

            EXPECT_EQ(m%size(), 2)
            EXPECT_TRUE(m%contains(10_i1))
            EXPECT_FALSE(m%contains(20_i1))
            EXPECT_TRUE(m%contains(30_i1))

            value => m%find(20_i1)
            EXPECT_FALSE(associated(value))
        END_TEST

        TEST('test_map_int8_string_remove_first_and_last')
            map(int8,string) :: m

            call m%add(1_i1, 'one')
            call m%add(2_i1, 'two')
            call m%add(3_i1, 'three')

            call m%remove(1_i1)

            EXPECT_EQ(m%size(), 2)
            EXPECT_FALSE(m%contains(1_i1))

            call m%remove(3_i1)

            EXPECT_EQ(m%size(), 1)
            EXPECT_TRUE(m%contains(2_i1))
            EXPECT_FALSE(m%contains(3_i1))
        END_TEST

        TEST('test_map_int8_string_remove_missing')       
            map(int8,string) :: m

            call m%add(10_i1, 'ten')
            call m%add(20_i1, 'twenty')

            call m%remove(30_i1)

            EXPECT_EQ(m%size(), 2)
            EXPECT_TRUE(m%contains(10_i1))
            EXPECT_TRUE(m%contains(20_i1))
        END_TEST

        TEST('test_map_int8_string_clear')        
            map(int8,string) :: m

            call m%add(1_i1, 'one')
            call m%add(2_i1, 'two')
            call m%add(3_i1, 'three')

            call m%clear()

            EXPECT_TRUE(m%is_empty())
            EXPECT_EQ(m%size(), 0)

            EXPECT_FALSE(m%contains(1_i1))
            EXPECT_FALSE(m%contains(2_i1))
            EXPECT_FALSE(m%contains(3_i1))
        END_TEST

        TEST('test_map_int8_string_growth')
            map(int8,string) :: m
            integer :: i
            character(16) :: value
            character(:), pointer :: found

            do i = 1, 100
                write(value,'(I0)') i
                call m%add(int(i, i1), trim(value))
            end do

            EXPECT_EQ(m%size(), 100)
            EXPECT_TRUE(m%capacity() >= 100)

            do i = 1, 100
                found => m%find(int(i, i1))

                EXPECT_TRUE(associated(found))

                write(value,'(I0)') i
                EXPECT_EQ(found, trim(value))
            end do
        END_TEST

        TEST('test_map_string_int32')
            map(string,int32) :: m
            integer(i4), allocatable :: value

            call m%add('one', 1_i4)
            call m%add('two', 2_i4)
            call m%add('three', 3_i4)

            EXPECT_EQ(m%size(), 3)

            value = m%find('two')

            EXPECT_TRUE(allocated(value))
            EXPECT_EQ(value, 2_i4)

            EXPECT_TRUE(m%contains('one'))
            EXPECT_FALSE(m%contains('four'))
        END_TEST

        TEST('test_map_string_int32_replace')
            map(string,int32) :: m
            integer(i4), pointer :: value

            call m%add('answer', 42_i4)
            call m%add('answer', 84_i4)

            EXPECT_EQ(m%size(), 1)

            value => m%find('answer')

            EXPECT_TRUE(associated(value))
            EXPECT_EQ(value, 84_i4)
        END_TEST

        TEST('test_map_int64_real64')
            map(int64,real64) :: m
            real(r8), pointer :: value

            call m%add(huge(0_i8), 1.5_r8)
            call m%add(-huge(0_i8), 2.5_r8)

            EXPECT_EQ(m%size(), 2)

            value => m%find(huge(0_i8))
            EXPECT_TRUE(associated(value))
            EXPECT_EQ(value, 1.5_r8)

            value => m%find(-huge(0_i8))
            EXPECT_TRUE(associated(value))
            EXPECT_EQ(value, 2.5_r8)
        END_TEST

        TEST('test_map_logical_int32')
            map(logical,int32) :: m
            integer(i4), pointer :: value

            call m%add(.true., 10_i4)
            call m%add(.false., 20_i4)

            EXPECT_EQ(m%size(), 2)

            value => m%find(.true.)
            EXPECT_TRUE(associated(value))
            EXPECT_EQ(value, 10_i4)

            value => m%find(.false.)
            EXPECT_TRUE(associated(value))
            EXPECT_EQ(value, 20_i4)
        END_TEST

        TEST('test_map_int8_string_iterator')       
            map(int8,string) :: m
            class(iterator), allocatable :: it
            integer(i1), pointer :: key
            character(:), pointer :: value
            integer :: count

            call m%add(10_i1, 'ten')
            call m%add(20_i1, 'twenty')
            call m%add(30_i1, 'thirty')

            it = m%get_iterator()

            count = 0

            do while (it%move_next())
                select type(kv => it%current)
                type is (map_int8_string_pair)
                    key => kv%key
                    value => kv%value

                    count = count + 1

                    EXPECT_TRUE(key == 10_i1 .or. key == 20_i1 .or. key == 30_i1)
                    EXPECT_TRUE(value == 'ten' .or. value == 'twenty' .or. value == 'thirty')
                end select
            end do

            EXPECT_EQ(count, 3)
        END_TEST

        TEST('test_map_int8_string_iterator_reset')        
            map(int8,string) :: m
            class(iterator), allocatable :: it

            call m%add(1_i1, 'one')
            call m%add(2_i1, 'two')

            it = m%get_iterator()

            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_FALSE(it%move_next())

            call it%reset()

            EXPECT_TRUE(it%move_next())
            EXPECT_TRUE(it%move_next())
            EXPECT_FALSE(it%move_next())
        END_TEST

        TEST('test_map_int8_string_iterator_assignment')
            map(int8,string) :: m
            class(iterator), allocatable :: it1
            class(iterator), allocatable :: it2

            call m%add(10_i1, 'ten')
            call m%add(20_i1, 'twenty')

            it1 = m%get_iterator()

            EXPECT_TRUE(it1%move_next())

            it2 = it1

            EXPECT_TRUE(associated(it2%current))
            select type(kv2 => it2%current)
            type is (map_int8_string_pair)
                select type(kv1 => it2%current)
                type is (map_int8_string_pair)
                    EXPECT_EQ(kv2%key, kv1%key)
                    EXPECT_EQ(kv2%value, kv1%value)
                end select
            end select
        END_TEST

        TEST('test_map_equatable_int32')
            map(equatable,int32) :: m
            class(equatable), allocatable :: a
            class(equatable), allocatable :: b
            integer(i4), pointer :: value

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

            call m%add(a, 100_i4)
            call m%add(b, 200_i4)

            EXPECT_EQ(m%size(), 2)
            EXPECT_TRUE(m%contains(a))
            EXPECT_TRUE(m%contains(b))

            value => m%find(a)
            EXPECT_TRUE(associated(value))
            EXPECT_EQ(value, 100_i4)
        END_TEST

        TEST('test_map_equatable_replace')        
            map(equatable,int32) :: m
            class(equatable), allocatable :: a
            integer(i4), pointer :: value

            allocate(test_object :: a)

            select type(a)
            type is(test_object)
                a%value = 10
            end select

            call m%add(a, 100_i4)
            call m%add(a, 200_i4)

            EXPECT_EQ(m%size(), 1)

            value => m%find(a)
            EXPECT_TRUE(associated(value))
            EXPECT_EQ(value, 200_i4)
        END_TEST

        TEST('test_map_object_int32')       
            map(object,int32) :: m
            class(object), allocatable :: a
            class(object), allocatable :: b
            integer(i4), pointer :: value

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

            call m%add(a, 100_i4)
            call m%add(b, 200_i4)

            EXPECT_EQ(m%size(), 2)
            EXPECT_TRUE(m%contains(a))
            EXPECT_TRUE(m%contains(b))

            value => m%find(a)
            EXPECT_TRUE(associated(value))
            EXPECT_EQ(value, 100_i4)
        END_TEST

        TEST('test_map_object_remove')        
            map(object,string) :: m
            class(object), allocatable :: a
            class(object), allocatable :: b
            character(:), pointer :: value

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

            call m%add(a, 'ten')
            call m%add(b, 'twenty')

            call m%remove(a)

            EXPECT_EQ(m%size(), 1)
            EXPECT_FALSE(m%contains(a))
            EXPECT_TRUE(m%contains(b))

            value => m%find(b)
            EXPECT_TRUE(associated(value))
            EXPECT_EQ(value, 'twenty')
        END_TEST

        TEST('test_map_any_int32')        
            map(any,int32) :: m
            integer(i4), pointer :: value

            call m%add(10_i4, 100_i4)
            call m%add(20_i4, 200_i4)
            call m%add('hello', 300_i4)
            call m%add(.true., 400_i4)

            EXPECT_EQ(m%size(), 4)

            EXPECT_TRUE(m%contains(10_i4))
            EXPECT_TRUE(m%contains(20_i4))
            EXPECT_TRUE(m%contains('hello'))
            EXPECT_TRUE(m%contains(.true.))

            EXPECT_FALSE(m%contains(10_i8))
            EXPECT_FALSE(m%contains('world'))

            value => m%find(10_i4)
            EXPECT_TRUE(associated(value))
            EXPECT_EQ(value, 100_i4)
        END_TEST

        TEST('test_map_any_replace')
            map(any,string) :: m
            class(*), allocatable :: key
            character(:), pointer :: value

            allocate(key, source='answer')

            call m%add(key, 'first')
            call m%add(key, 'second')

            EXPECT_EQ(m%size(), 1)

            value => m%find(key)

            EXPECT_TRUE(associated(value))
            EXPECT_EQ(value, 'second')
        END_TEST

        TEST('test_map_any_remove')
            map(any,int32) :: m

            call m%add(10_i4, 100_i4)
            call m%add('hello', 200_i4)
            call m%add(.true., 300_i4)

            call m%remove('hello')

            EXPECT_EQ(m%size(), 2)

            EXPECT_TRUE(m%contains(10_i4))
            EXPECT_TRUE(m%contains(.true.))
            EXPECT_FALSE(m%contains('hello'))

            call m%remove('hello')

            EXPECT_EQ(m%size(), 2)
        END_TEST
    end block
END_TESTPROGRAM
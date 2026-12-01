#include <assertion.inc>

TESTPROGRAM(test_custom_types)

    block
        use test_custom_point, only: point
        use test_custom_tag, only: tag, tag_hash_calls
        use collections_iterator, only: iterator
        use collections_deque_point, only: deque_point
        use collections_list_point, only: list_point
        use collections_queue_point, only: queue_point
        use collections_stack_point, only: stack_point
        use collections_set_point, only: set_point
        use collections_set_tag, only: set_tag
        use collections_map_point_point, only: map_point_point, map_point_point_pair
        use collections_map_string_point, only: map_string_point
        use collections_map_tag_int32, only: map_tag_int32

        TEST('test_deque_push_pop')
            type(deque_point) :: d
            integer :: i

            call d%push_back(point(1, 1))
            call d%push_back(point(2, 2))
            call d%push_front(point(0, 0))
            do i = 1, 20
                call d%push_back(point(i, -i))
            end do

            EXPECT_TRUE(d%size() == 23)
            EXPECT_TRUE(d%pop_front() == point(0, 0))
            EXPECT_TRUE(d%pop_back() == point(20, -20))
            EXPECT_TRUE(d%peek_front() == point(1, 1))
            EXPECT_TRUE(d%peek_back() == point(19, -19))
        END_TEST

        TEST('test_deque_constructors')
            type(deque_point) :: d, e

            d = deque_point([point(7, 7), point(8, 8)])
            e = deque_point(d)

            EXPECT_TRUE(d%size() == 2)
            EXPECT_TRUE(e%size() == 2)
            EXPECT_TRUE(e%peek_front() == point(7, 7))
            EXPECT_TRUE(e%peek_back() == point(8, 8))
        END_TEST

        TEST('test_list_contains_remove')
            type(list_point) :: l
            integer :: i

            do i = 1, 10
                call l%add(point(i, 2*i))
            end do

            EXPECT_TRUE(l%contains(point(3, 6)))
            EXPECT_FALSE(l%contains(point(3, 7)))

            call l%remove(point(3, 6))

            EXPECT_FALSE(l%contains(point(3, 6)))
            EXPECT_TRUE(l%size() == 9)
            EXPECT_TRUE(l%get(3) == point(4, 8))
        END_TEST

        TEST('test_list_iterator')
            type(list_point) :: l
            class(iterator), allocatable :: it
            integer :: i, total

            do i = 1, 10
                call l%add(point(i, 0))
            end do

            total = 0
            it = l%get_iterator()
            do while (it%move_next())
                select type (value => it%current)
                type is (point)
                    total = total + value%x
                end select
            end do

            EXPECT_TRUE(total == 55)
        END_TEST

        TEST('test_queue_fifo')
            type(queue_point) :: q
            integer :: i

            do i = 1, 12
                call q%enqueue(point(i, i))
            end do

            EXPECT_TRUE(q%dequeue() == point(1, 1))
            EXPECT_TRUE(q%peek() == point(2, 2))
            EXPECT_TRUE(q%size() == 11)
        END_TEST

        TEST('test_stack_lifo')
            type(stack_point) :: s
            type(queue_point) :: q
            integer :: i

            do i = 1, 12
                call s%push(point(i, i))
            end do

            EXPECT_TRUE(s%pop() == point(12, 12))
            EXPECT_TRUE(s%peek() == point(11, 11))
            EXPECT_TRUE(s%size() == 11)

            q = queue_point(s)
            EXPECT_TRUE(q%size() == 11)
        END_TEST

        TEST('test_set_byte_hash')
            type(set_point) :: st
            integer :: i

            do i = 1, 40
                call st%add(point(mod(i, 10), 0))
            end do

            EXPECT_TRUE(st%size() == 10)
            EXPECT_TRUE(st%contains(point(4, 0)))

            call st%remove(point(4, 0))

            EXPECT_FALSE(st%contains(point(4, 0)))
            EXPECT_TRUE(st%size() == 9)
        END_TEST

        TEST('test_set_object_hash')
            type(set_tag) :: st

            tag_hash_calls = 0
            call st%add(tag(id=1, note=10))
            call st%add(tag(id=1, note=99))
            call st%add(tag(id=2, note=0))

            EXPECT_TRUE(st%size() == 2)
            EXPECT_TRUE(st%contains(tag(id=1, note=-5)))
            EXPECT_TRUE(tag_hash_calls > 0)
        END_TEST

        TEST('test_map_custom_key_and_value')
            type(map_point_point) :: m
            type(point), pointer :: found
            integer :: i

            do i = 1, 30
                call m%add(point(i, 0), point(0, i))
            end do
            call m%add(point(5, 0), point(5, 5))

            EXPECT_TRUE(m%size() == 30)
            EXPECT_TRUE(m%get(point(5, 0)) == point(5, 5))

            found => m%find(point(7, 0))
            EXPECT_TRUE(found == point(0, 7))

            call m%remove(point(7, 0))
            EXPECT_FALSE(m%contains(point(7, 0)))

            m = map_point_point([map_point_point_pair(point(1, 2), point(3, 4))])
            EXPECT_TRUE(m%size() == 1)
            EXPECT_TRUE(m%get(point(1, 2)) == point(3, 4))
        END_TEST

        TEST('test_map_custom_value')
            type(map_string_point) :: m

            call m%add('a', point(1, 1))
            call m%add('bb', point(2, 2))

            EXPECT_TRUE(m%size() == 2)
            EXPECT_TRUE(m%get('bb') == point(2, 2))
            EXPECT_TRUE(m%contains('a'))
        END_TEST

        TEST('test_map_object_key')
            type(map_tag_int32) :: m

            tag_hash_calls = 0
            call m%add(tag(id=3, note=1), 30_int32)
            call m%add(tag(id=3, note=2), 33_int32)

            EXPECT_TRUE(m%size() == 1)
            EXPECT_TRUE(m%get(tag(id=3, note=0)) == 33_int32)
            EXPECT_TRUE(tag_hash_calls > 0)
        END_TEST
    end block
END_TESTPROGRAM

#include <assertion.inc>
#include <macro.inc>
#define list(x) MACRO_CAT2(list_,x)

TESTPROGRAM(test_integration)
    block
        use, intrinsic :: iso_fortran_env, only : &
            i4 => int32, i8 => int64, r4 => real32, r8 => real64

        use collections
        use collections_query
        use test_utils

        TEST('test_chain_list')
            type(list(int32)) :: l

            call l%add(1_i4)
            call l%add(3_i4)
            call l%insert(2, 2_i4)
            call l%add(4_i4)
            call l%add(5_i4)
            call l%add(6_i4)

            EXPECT_EQ(l%count(), 6)
            
            l = list(int32)((l) .where. (predicate(is_even)) .take. 2)
            EXPECT_EQ(l%get(1), 2)
            EXPECT_EQ(l%get(2), 4)
        END_TEST
    end block
END_TESTPROGRAM
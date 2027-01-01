#include <macro.inc>
#define deque(x) MACRO_CAT2(deque_,x)
#define list(x) MACRO_CAT2(list_,x)
#define map(K,V) MACRO_CAT4(map_,K,_,V)
#define queue(x) MACRO_CAT2(queue_,x)
#define hashset(x) MACRO_CAT2(set_,x)
#define stack(x) MACRO_CAT2(stack_,x)

use collections
use collections_query
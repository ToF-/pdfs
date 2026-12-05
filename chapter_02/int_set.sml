use "ordered.sml";
use "unbalanced_set.sml";

structure IntElement: Ordered = 
struct
  type T = int
  fun lt (x, y) = x < y
  fun eq (x, y) = x = y
  fun leq (x, y) = x <= y
end

structure IntSet = UnbalancedSet(IntElement)

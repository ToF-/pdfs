use "ordered.sml";
use "unbalanced_map.sml";

structure IntKey: Ordered =
struct
  type T = int
  fun lt (x, y) = x < y
  fun eq (x, y) = x = y
  fun leq (x, y) = x <= y
end

structure IntMap = UnbalancedMap(IntKey)

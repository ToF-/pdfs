use "ordered.sml";
use "heap.sml";
use "leftist_heap.sml";

structure IntOrdered : Ordered =
struct
  type T = int
  fun eq (a, b) = (a = b)
  fun lt (a, b) = (a < b)
  fun leq (a, b) = (a <= b)
end

structure IntHeap = LeftistHeap(IntOrdered)


use "ordered.sml";
use "heap.sml";
use "int_ordered.sml";
use "leftist_heap.sml";

structure IntHeap = LeftistHeap(IntOrdered)


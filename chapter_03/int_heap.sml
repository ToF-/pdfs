use "ordered.sml";
use "heap.sml";
use "int_ordered.sml";
use "leftist_heap.sml";

structure IntHeap = LeftistHeap(IntOrdered)

fun pp h = (print (IntHeap.pretty_print Int.toString h));
val e = IntHeap.empty;
val ins = IntHeap.insert;
val min = IntHeap.findMin;

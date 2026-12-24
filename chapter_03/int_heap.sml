use "ordered.sml";
use "heap.sml";
use "int_ordered.sml";
use "binomial_heap.sml";
use "explicit_min.sml";

structure IntHeap = ExplicitMin(BinomialHeap(IntOrdered))

fun pp h = (print (IntHeap.prettyPrint Int.toString h));
val e = IntHeap.empty;
val ins = IntHeap.insert;
val min = IntHeap.findMin;
val fl = IntHeap.fromList;

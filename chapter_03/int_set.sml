use "ordered.sml";
use "set.sml";
use "int_ordered.sml";
use "red_black_set.sml";

structure IntSet = RedBlackSet(IntOrdered)

val e = IntSet.empty;
val ins = IntSet.insert;
val mem = IntSet.member;
val fl = IntSet.fromList;
fun pp s = (print (IntSet.prettyPrint Int.toString s));



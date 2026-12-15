use "unbalanced_set.sml";
use "int_set.sml";
use "../unit_test.sml";

val assert_bool_eq = assert_equal Bool.toString

fun runTests () = 
let 
  val s = IntSet.insert(42, IntSet.insert(4807,IntSet.insert(17, IntSet.insert(23,
  IntSet.insert(42, IntSet.empty)))));
  val t = IntSet.complete(42,3);
in 
  assert_bool_eq ( IntSet.member(423,s)) false;
  assert_bool_eq ( IntSet.member(42,s)) true;
  assert_bool_eq ( IntSet.member(4807,s)) true;
  assert_bool_eq ( IntSet.member(23,s)) true;
  assert_bool_eq ( IntSet.member(17,s)) true;
  assert_bool_eq ( IntSet.member(42,t)) true;
        print "All tests passed!\n";
        OS.Process.exit OS.Process.success
    end
    handle TestFailure msg =>
        (print ("TEST FAILED: " ^ msg ^ "\n");
         OS.Process.exit OS.Process.failure)

val () = runTests ()








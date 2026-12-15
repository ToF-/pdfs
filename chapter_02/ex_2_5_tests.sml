use "unbalanced_map.sml";
use "int_map.sml";
use "../unit_test.sml";


val assert_string_eq = assert_equal (fn x => x)

fun runTests () = 
let 
  val m = IntMap.bind(17, "qux", IntMap.bind(23, "bar", IntMap.bind(42, "foo",
  IntMap.empty)))
in 
  assert_string_eq ( IntMap.lookup(42,m)) "foo";
        print "All tests passed!\n";
        OS.Process.exit OS.Process.success
    end
    handle TestFailure msg =>
        (print ("TEST FAILED: " ^ msg ^ "\n");
         OS.Process.exit OS.Process.failure)

val () = runTests ()








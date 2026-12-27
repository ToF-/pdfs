use "../unit_test.sml";
use "red_black_set.sml";


fun runTests () =
    let
      val h = IntHeap.fromList([42,23,17])
    in
        assert_int_eq 17 (IntHeap.findMin h);
        assert_int_eq 23 (IntHeap.findMin (IntHeap.deleteMin h));
        print "All tests passed!\n";
        OS.Process.exit OS.Process.success
    end
    handle TestFailure msg =>
        (print ("TEST FAILED: " ^ msg ^ "\n");
         OS.Process.exit OS.Process.failure)

val () = runTests ()



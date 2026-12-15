use "../unit_test.sml";
use "int_heap.sml";


fun runTests () =
    let
      val h = IntHeap.insert(17,
      IntHeap.insert(23,
      IntHeap.insert(42,
      IntHeap.empty)))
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



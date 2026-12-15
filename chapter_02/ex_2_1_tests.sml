use "../unit_test.sml";
use "ex_2_1.sml";

fun listToString (elemToStr : 'a -> string) (xs : 'a list) : string =
    "[" ^ String.concatWith ", " (map elemToStr xs) ^ "]"

val intListToString = listToString Int.toString
val intListListToString = listToString intListToString

val assert_int_eq = assert_equal Int.toString
val assert_int_list_eq = assert_equal intListToString
val assert_suffixes_eq = assert_equal intListListToString

fun runTests () =
    let
        val xs = [1, 2, 3, 4]
    in
        assert_suffixes_eq (suffixes xs) [[1, 2, 3, 4], [2, 3, 4], [3, 4], [4], []];
        print "All tests passed!\n";
        OS.Process.exit OS.Process.success
    end
    handle TestFailure msg =>
        (print ("TEST FAILED: " ^ msg ^ "\n");
         OS.Process.exit OS.Process.failure)

val () = runTests ()



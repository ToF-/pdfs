use "ex_2_1.sml";

(* Simple assertion helper *)
exception TestFailure of string

fun assert (msg : string) (cond : bool) : unit =
    if cond then ()
    else raise TestFailure msg

fun assertRaises (msg : string) (f : unit -> 'a) : unit =
    (f (); raise TestFailure (msg ^ " (expected exception, none raised)"))
    handle TestFailure e => raise TestFailure e
         | _ => ()

fun assert_equal (toStr : ''a -> string) (actual : ''a) (expected : ''a) : unit =
    if actual = expected then ()
    else raise TestFailure ("Expected " ^ toStr expected ^ ", but got " ^ toStr actual)

fun listToString (elemToStr : 'a -> string) (xs : 'a list) : string =
    "[" ^ String.concatWith ", " (map elemToStr xs) ^ "]"

val intListToString = listToString Int.toString
val intListListToString = listToString intListToString

(* Partial application creates specialized assertions *)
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



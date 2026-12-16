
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


val assert_int_eq = assert_equal Int.toString


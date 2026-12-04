
use "stack.sml";

structure CustomStack: Stack =
    struct
        datatype 'a Stack = Nil | Cons of 'a * 'a Stack

        val empty = Nil
        fun isEmpty Nil = true | isEmpty _ = false
        fun cons (x, s) = Cons (x, s)
        fun head Nil = raise Empty
          | head (Cons (x, s)) = x
        fun tail Nil = raise Empty
          | tail (Cons (x, s)) = s
          infixr 5 ++
        fun Nil ++ s = s
          | (Cons (x, xs)) ++ ys = cons (x, (xs ++ ys))
    end


use "ordered.sml";
use "heap.sml";

functor LeftistHeap(Element: Ordered): Heap =
struct
  structure Elem = Element

  datatype Heap = E | T of int * Elem.T * Heap * Heap

  exception EMPTY

  (* rank = length of right spine (path to the rightmost node) *)

  fun rank E = 0
    | rank (T (r, _, _, _)) = r

  (* grow a tree while satisfying the leftist heap property:
  rank of left subtree ≥ rank of right subtree *)

  fun makeT (x, a, b) =
    if rank a >= rank b then T (rank b + 1, x, a, b)
    else T (rank a + 1, x, b, a)

  val empty = E

  fun weight E = 0
    | weight (T (w, _, _, _)) = w

  fun makeW (x, a, b) =
    if weight a >= weight b then T (1 + weight b + weight a, x, a, b)
    else T (1 + weight a + weight b, x, b, a)

  fun isEmpty E = true
    | isEmpty _ = false

  (*
  fun merge (h, E) = h
    | merge (E, h) = h
    | merge (h1 as T (_, x, a1, b1), h2 as T (_, y, a2, b2)) =
        if Elem.leq (x, y) then makeW (x, a1, merge (b1, h2))
        else makeW (y, a2, merge (h1, b2))
        *)


  fun merge(h, E) = h
    | merge(E, h) = h
    | merge(h1 as T (w1, x, a1, b1), h2 as T (w2, y, a2, b2)) =
    let 
      val w = w1 + w2
    in 
      if Elem.leq (x,y) then 
        let
          val wb = weight b1 + w2
        in
          if weight a1 >= wb then
            T (w, x, a1, merge (b1, h2))
          else
            T (w, x, merge (b1, h2), a1)
        end
          else
            let
              val wb = w1 + weight b2
            in
              if weight a2 >= wb then
                T (w, y, a2, merge (h1, b2))
              else
                T (w, y, merge (h1, b2), a2)
            end
    end

  fun insert(x,h) = merge( T(1, x, E, E), h)

  (*
  fun insert (x, E) = T (1, x, E, E)
    | insert (x, T (r, y, a, b)) =
        if Elem.leq (x, y) then
          if rank a > rank b then
            let val c = insert (y, b);
            in T (rank c + 1, x, a, c)
            end
          else

            let val c = insert (y, a);
            in T (r, x, c, b)
            end
        else if rank a > rank b then
          let val c = insert (x, b);
          in T (rank c + 1, y, a, c)
          end
        else
          let val c = insert (x, a);
          in T (r, y, c, b)
          end

          *)
  fun fromList [] = raise Empty
    | fromList xs =
        let
          fun heaps [] = []
            | heaps (x :: xs) =
                T (1, x, E, E) :: heaps xs
          fun pairs [] = []
            | pairs [h] = [h]
            | pairs (h :: g :: gs) =
                merge (h, g) :: pairs gs
          fun mergePairs [] = []
            | mergePairs [x] = [x]
            | mergePairs xs =
                mergePairs (pairs xs)
          fun first [] = raise Empty
            | first (x :: xs) = x
        in
          first (mergePairs (heaps xs))
        end


  fun findMin E = raise EMPTY
    | findMin (T (_, x, a, b)) = x

  fun deleteMin E = raise EMPTY
    | deleteMin (T (_, x, a, b)) = merge (a, b)

  fun prettyPrint to_s h =
    let
      fun tabs n =
        CharVector.tabulate (n, fn _ => #" ");
      fun pp l E =
            (tabs l) ^ "E"
        | pp l (T (r, x, a, b)) =
            (tabs l) ^ "T " ^ (Int.toString r) ^ " " ^ (to_s x) ^ "\n"
            ^ pp (l + 1) b ^ "\n" ^ pp (l + 1) a ^ " "
    in
      pp 0 h ^ "\n"
    end
end

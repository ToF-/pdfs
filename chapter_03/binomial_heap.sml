use "ordered.sml";
use "heap.sml";

functor BinomialHeap(Element: Ordered) : Heap =
struct
  structure Elem = Element

  datatype Tree = Node of int * Elem.T * Tree list
  type Heap = Tree list

  val empty = []
  fun isEmpty ts = null ts

  fun rank (Node (r, x, c)) = r
  fun root (Node (r, x, c)) = x
  fun link (t1 as Node (r, x1, c1), t2 as Node (_, x2, c2)) =
    if Elem.leq (x1, x2) then Node (r+1, x1, t2::c1)
    else Node (r+1, x2, t1::c2)
  fun insTree (t,[]) = [t]
    | insTree (t, ts as t' :: ts') = 
    if rank t < rank t' then t :: ts else insTree (link (t,t'), ts')

  fun insert (x, ts) = insTree (Node (0, x, []), ts)

  fun merge (ts1, []) = ts1
    | merge ([], ts2) = ts2
    | merge (ts1 as t1 :: ts'1, ts2 as t2 :: ts'2) = 
    if rank t1 < rank t2 then t1 :: merge (ts'1, ts2)
    else if rank t2 < rank t1 then t2 :: merge (ts'1, ts'2)
    else insTree (link (t1,t2), merge (ts'1, ts'2))

  fun removeMinTree [] = raise Empty
    | removeMinTree [t] = (t, [])
    | removeMinTree (t :: ts) =
    let val (t', ts') = removeMinTree ts
    in if Elem.leq (root t, root t') then (t, ts) else (t', t::ts') end

  (* fun findMin ts = let val (t, _) = removeMinTree ts in root t end *)

  fun findMin [] = raise Empty
    | findMin [t] = root t
    | findMin (t :: ts) =
    let
      val x = root t;
      val y = findMin ts;
    in 
      if Elem.leq (x, y) then x else y
    end

  fun deleteMin ts =
  let val (Node (_, x, ts1), ts2) = removeMinTree ts
    in merge (rev ts1, ts2) end


  fun prettyPrint to_s h = 
  let
  fun pp [] = "]"
    | pp [Node (r, x, c)] = (Int.toString r) ^ "#" ^ (to_s x) ^ " [" ^ pp c ^
    "]]"
    | pp (Node (r, x, c) :: ts) =
      (Int.toString r) ^ "#" ^ (to_s x) ^ " [" ^ pp c ^ "," ^ pp ts
  in
    "[" ^ pp h ^ "\n"
  end

  fun fromList xs = foldl insert empty xs

end

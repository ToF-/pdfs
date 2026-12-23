use "ordered.sml";
use "heap.sml";

functor BinomialHeap(Element: Ordered) : Heap =
struct
  structure Elem = Element

  datatype Tree = Node of Elem.T * Tree list
  type Heap = (int * Tree) list

  val empty = []
  fun isEmpty ts = null ts


  fun rank [] = raise Empty
    | rank ((r,t) :: _) = r

  fun root (Node (x, _)) = x

  fun link (t1 as Node (x1, c1), t2 as Node (x2, c2)) =
    if Elem.leq (x1, x2) then Node (x1, t2::c1)
    else Node (x2, t1::c2)

  fun insTree (r,t,[]) = [(r, t)]
    | insTree (r,t,(r',t')::ts) =
      if r < r' then (r,t)::(r',t')::ts
      else insTree (r+1, link (t,t'), ts)

  fun insert (x, ts) = insTree (0, Node (x, []), ts)

  fun merge (ts1, []) = ts1
    | merge ([], ts2) = ts2
    | merge (ts1 as t1 :: ts'1, ts2 as t2 :: ts'2) = 
    if rank t1 < rank t2 then t1 :: merge (ts'1, ts2)
    else if rank t2 < rank t1 then t2 :: merge (ts'1, ts'2)
    else insTree (rank t1 + 1, link (t1,t2), merge (ts'1, ts'2))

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
  let val (Node (x, ts1), ts2) = removeMinTree ts
    in merge (rev ts1, ts2) end


  fun prettyPrint to_s h = 
  let
  fun pp [] = "]"
    | pp [Node (x, c)] = "#" ^ (to_s x) ^ " [" ^ pp c ^ "]]"
    | pp (Node (x, c) :: ts) = "#" ^ (to_s x) ^ " [" ^ pp c ^ "," ^ pp ts
  in
    "[" ^ pp h ^ "\n"
  end

  fun fromList xs = foldl insert empty xs

end

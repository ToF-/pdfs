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

  fun link ((r, t1 as Node (x1, c1)), (_, t2 as Node (x2, c2))) =
    if Elem.leq (x1, x2) then (r + 1, Node (x1, t2 :: c1))
    else (r + 1, Node (x2, t1::c2))

  fun insTree (t, []) = [t]
    | insTree (t1 as (r1, _), ts as (t2 as (r2, _)) :: ts') =
      if r1 < r2 then  t1 :: ts
      else insTree (link (t1, t2), ts')

  fun insert (x, ts) = insTree ((0, Node (x, [])), ts)

  fun merge (ts1, []) = ts1
    | merge ([], ts2) = ts2
    | merge (ts1 as (t1 as (r1, _)) :: ts1', ts2 as (t2 as (r2, _)):: ts2') =
    if r1 < r2 then t1 :: merge (ts1', ts2)
    else if r2 < r1 then t2 :: merge (ts1, ts2')
    else insTree (link (t1, t2), merge (ts1', ts2'))


  fun removeMinTree [] = raise Empty
    | removeMinTree [t] = (t, [])
    | removeMinTree ((t as (_, Node (x, _))) :: ts) =
    let val (t' as (_, Node (x', _)), ts') = removeMinTree ts
    in if Elem.leq (x, x') then (t, ts) else (t', t :: ts') end

  fun findMin ts = let val ((_, Node (x, _)), ts')  = removeMinTree ts in x end

  fun deleteMin ts =
  let val ((r, Node (_, c)), ts') = removeMinTree ts
    fun addRanks (_, []) = []
      | addRanks (k, t :: rest) = (k, t) :: addRanks (k - 1, rest)
  in merge (rev (addRanks (r - 1, c)), ts')
  end


  fun prettyPrint to_s h = 
  let
    fun ppc [] = "]"
      | ppc [Node (x, c)] = "#" ^ (to_s x) ^ " [" ^ ppc c ^ "]" 
      | ppc (Node (x, c) :: ts) = "#" ^ (to_s x) ^ " [" ^ ppc c ^ "," ^ ppc ts 
    fun pp [] = "]"
      | pp [(r,Node (x, c))]  = Int.toString r ^ "#" ^ (to_s x) ^ " [" ^ ppc c ^
      "]"
      | pp ((r,Node (x, c)) :: ts)  = Int.toString r ^ "#" ^ (to_s x) ^ " [" ^ ppc c ^ "," ^ pp ts
  in
    "[" ^ pp h ^ "\n"
  end

  fun fromList xs = foldl insert empty xs

end

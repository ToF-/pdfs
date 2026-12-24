use "heap.sml";

functor ExplicitMin(H: Heap) : Heap = 
struct
  structure Elem = H.Elem
  datatype Heap = E | NE of Elem.T * H.Heap

  val empty = E
  fun isEmpty (E) = true
    | isEmpty (NE (_,_)) = false

  fun insert (x, E) = NE (x, H.empty)
    | insert (x, NE (y, h)) =
    if Elem.leq (x, y) then NE (x, H.insert (y, h))
    else NE (y, H.insert (x, h))

  fun merge (E, h) = h
    | merge (h, E) = h
    | merge (NE (x, h1), NE (y, h2)) =
    if Elem.leq (x, y) then NE (x, H.insert (y, H.merge (h1, h2)))
    else NE (y, H.insert (x, H.merge (h1, h2)))

  fun findMin E = raise Empty
    | findMin (NE (x, _)) = x

  fun deleteMin E = raise Empty
    | deleteMin (NE (x, h)) = 
    if H.isEmpty h then E
    else
      let val y = H.findMin h; val h' = H.deleteMin h;
         in NE (y, h') end

    fun prettyPrint _ E = "E"
      | prettyPrint to_s (NE (x, h)) =
      "NE " ^ to_s(x) ^ " " ^ H.prettyPrint to_s h

    fun fromList [] = E
      | fromList xs =
      let
        val h = H.fromList xs;
        val x = H.findMin h;
        val h' = H.deleteMin h;
      in NE (x, h')
      end
end


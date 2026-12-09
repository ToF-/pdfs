use "set.sml";
use "ordered.sml";

functor UnbalancedSet(Element: Ordered) : Set =
struct
  type Elem = Element.T
  datatype Tree = E | T of Tree * Elem * Tree
  type Set = Tree

  exception EXIST
  val empty = E

  fun member (x, s) =
  let 
    fun find (E, NONE) = false
      | find (E, SOME c) = Element.eq(x,c)
      | find (T(a, y, b), c) =
      if Element.lt (x, y) then find(a, c)
      else find(b, SOME y)
  in
    find (s, NONE)
  end


  fun insert (x, s) = 
  let 
    fun insert_ex (E, NONE) = T(E, x, E)
      | insert_ex (E, SOME c) = if Element.eq(x,c) then raise EXIST
                                else T(E, x, E)
      | insert_ex (T (a, y, b), c) = 
      if Element.lt (x, y) then T (insert_ex (a, c), y, b)
      else T (a, y, insert_ex (b,SOME y))
  in 
    insert_ex (s, NONE) handle EXIST => s
  end
  end


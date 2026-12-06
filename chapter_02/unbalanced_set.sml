
use "set.sml";
use "ordered.sml";

functor UnbalancedSet(Element: Ordered) : Set =
struct
  type Elem = Element.T
  datatype Tree = E | T of Tree * Elem * Tree
  type Set = Tree

  val empty = E

  fun member (x, s) =
  let 
    fun find (x, E, NONE) = false
      | find (x, E, SOME c) = Element.eq(x,c)
      | find (x, T(a, y, b), c) =
      if Element.lt (x, y) then find(x, a, c)
      else find(x, b, SOME y)
  in
    find (x, s, NONE)
  end


    fun insert (x, E) = T(E, x, E)
      | insert (x, s as T (a, y, b)) =
      if Element.lt (x, y) then T (insert (x, a), y, b)
      else if Element.lt (y, x) then T (a, y, insert (x, b))
      else s
  end


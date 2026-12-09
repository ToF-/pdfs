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
    fun member' (E, NONE) = false
      | member' (E, SOME c) = Element.eq(x,c)
      | member' (T(a, y, b), c) =
      if Element.lt (x, y) then member'(a, c)
      else member'(b, SOME y)
  in
    member' (s, NONE)
  end

  fun insert (x, s) = 
  let 
    fun insert' (E, NONE) = T(E, x, E)
      | insert' (E, SOME c) = if Element.eq(x,c) then raise EXIST
                              else T(E, x, E)
      | insert' (T (a, y, b), c) = 
      if Element.lt (x, y) then T (insert' (a, c), y, b)
      else T (a, y, insert' (b,SOME y))
  in 
    insert' (s, NONE) handle EXIST => s
  end

  fun complete (x,0) = E
    | complete (x,d) = 
    let val s = complete (x, d - 1)
  in T (s, x, s)
  end

  fun balanced (x,0) = E
    | balanced (x,n) = 
    let 
      val s = balanced (x, n div 2)
    in
      if n mod     2 = 1 then 
        T (s, x, s)
      else
        let
          val t = balanced (x, n div 2 - 1)
    in T (s, x, t)
    end
        end
    end


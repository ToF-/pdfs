use "finite_map.sml";
use "ordered.sml";

functor UnbalancedMap(Key: Ordered) : FiniteMap =
struct
  type Key = Key.T
  datatype 'a Tree = E | T of 'a Tree * Key * 'a * 'a Tree
  type 'a Map = 'a Tree

  exception NOTFOUND

  val empty = E

  fun bind (k,x,E) = T (E, k, x, E)
    | bind (k,x,T (a,i,y,b)) =
    if Key.lt(k,i) then T (bind (k,x,a),i,y,b)
    else if Key.lt(i,k) then T (a,i,y, bind (k,x,b))
    else T (a,i,x,b)

  fun lookup (k,E) = raise NOTFOUND
    | lookup (k, T (a,i,x,b)) =
    if Key.lt(k,i) then lookup (k,a)
    else if Key.lt(i,k) then lookup (k,b)
    else x
end




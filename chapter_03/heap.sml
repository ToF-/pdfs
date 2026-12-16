use "ordered.sml";

signature Heap =
sig
  structure Elem : Ordered
  type Heap

  val empty : Heap
  val isEmpty : Heap -> bool
  val insert :  Elem.T * Heap -> Heap
  val merge : Heap * Heap -> Heap
  val findMin : Heap -> Elem.T
  val deleteMin : Heap -> Heap
  val prettyPrint : (Elem.T -> string) -> Heap -> string
  val fromList: Elem.T list -> Heap
end

module type Day = sig
  type t

  val parse : string Iter.t -> t
  val part_1 : t -> unit
  val part_2 : t -> unit
end

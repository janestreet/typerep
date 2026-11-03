open! Base

module type S0 = sig
  type t : any

  val name : string
end

module type S1 = sig
  kind_ a

  type ('a : a) t : any

  val name : string
end

module type S2 = sig
  kind_ a
  kind_ b

  type ('a : a, 'b : b) t : any

  val name : string
end

module type S3 = sig
  kind_ a
  kind_ b
  kind_ c

  type ('a : a, 'b : b, 'c : c) t : any

  val name : string
end

module type S4 = sig
  kind_ a
  kind_ b
  kind_ c
  kind_ d

  type ('a : a, 'b : b, 'c : c, 'd : d) t : any

  val name : string
end

module type S5 = sig
  kind_ a
  kind_ b
  kind_ c
  kind_ d
  kind_ e

  type ('a : a, 'b : b, 'c : c, 'd : d, 'e : e) t : any

  val name : string
end

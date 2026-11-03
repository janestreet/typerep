@@ portable

open! Base

(** runtime representation of the name of type ['a]. Useful for representing types with a
    nominal notion of equality *)

type ('a : any) t : value mod contended portable
type ('a : any) typename = 'a t

val create : ('a : any). ?name:string -> unit -> 'a t
val static : unit t

(** nominal type equality test *)
val same : ('a : any) ('b : any). 'a t -> 'b t -> bool

val same_witness : ('a : any) ('b : any). 'a t -> 'b t -> ('a, 'b) Type_equal.t option
val same_witness_exn : ('a : any) ('b : any). 'a t -> 'b t -> ('a, 'b) Type_equal.t

(** a runtime representation of fully applied type ['a] *)
module Key : sig
  type t : value mod contended portable

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val hash : t -> int
  val sexp_of_t : t -> Sexp.t
end

val key : ('a : any). 'a t -> Key.t

(** an untyped runtime representation of non applied type *)
module Uid : sig
  type t : value mod contended portable

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val hash : t -> int
  val name : t -> string
  val sexp_of_t : t -> Sexp.t
end

val uid : ('a : any). 'a t -> Uid.t

(** For debugging it is better to call [Key.sexp_of_t] as that'll include all the [name]s
    of the type parameters of ['a], if any. *)
val name : ('a : any). 'a t -> string

module Tuple_l : sig
  type ('a : any) typename := 'a t

  module Internal_use_only : sig
    module Boxed : sig
      module Element : sig
        type t = T : string option * 'a typename -> t
      end

      type t = Element.t list

      (** Generate a typename for the element at some index within a particular labeled
          tuple type. For example, [typename_of_element typename_of_t 1] produces a
          typename which uniquely identifies [label:string] within the [t] described
          above.

          This function is deterministic and injective. *)
      val typename_of_index : _ typename -> int -> _ typename

      (** Generate a typename for the labeled tuple containing these elements. For
          example, [type t = int * label:string] has the elements
          [[ T (None, typename_of_int); T (Some "label", typename_of_string) ]].

          This function is deterministic and injective. *)
      val typename_of_t : t -> _ typename
    end

    module Unboxed : sig
      module Element : sig
        type (_ : any) t = T : ('a : any). string option * 'a typename -> 'a t
      end

      type (_ : any) t =
        | T2 :
            ('tuple : any) ('a : any) ('b : any).
            'a Element.t * 'b Element.t
            -> 'tuple t
        | T3 :
            ('tuple : any) ('a : any) ('b : any) ('c : any).
            'a Element.t * 'b Element.t * 'c Element.t
            -> 'tuple t
        | T4 :
            ('tuple : any) ('a : any) ('b : any) ('c : any) ('d : any).
            'a Element.t * 'b Element.t * 'c Element.t * 'd Element.t
            -> 'tuple t
        | T5 :
            ('tuple : any) ('a : any) ('b : any) ('c : any) ('d : any) ('e : any).
            'a Element.t * 'b Element.t * 'c Element.t * 'd Element.t * 'e Element.t
            -> 'tuple t

      (** Generate a typename for the labeled tuple containing these elements. For
          example, [type t = #(int * label:string)] has the elements
          [ T2 (T (None, typename_of_int), T (Some "label", typename_of_string)) ].

          This function is deterministic and injective. *)
      val typename_of_t : ('a : any). 'a t -> 'a typename
    end
  end
end

module type S0 = sig @@ portable
  type t : any

  val typename_of_t : t typename
end

module Make0 (X : Named_intf.S0) : S0 with type t := X.t

module type S1 = sig @@ portable
  kind_ a

  type ('a : a) t : any

  val typename_of_t : ('a : a). 'a typename -> 'a t typename
end

module Make1 (X : Named_intf.S1) : S1 with kind_ a := X.a and type ('a : X.a) t := 'a X.t

module type S2 = sig @@ portable
  kind_ a
  kind_ b

  type ('a : a, 'b : b) t : any

  val typename_of_t : ('a : a) ('b : b). 'a typename -> 'b typename -> ('a, 'b) t typename
end

module Make2 (X : Named_intf.S2) :
  S2
  with kind_ a := X.a
   and kind_ b := X.b
   and type ('a : X.a, 'b : X.b) t := ('a, 'b) X.t

module type S3 = sig @@ portable
  kind_ a
  kind_ b
  kind_ c

  type ('a : a, 'b : b, 'c : c) t : any

  val typename_of_t
    : ('a : a) ('b : b) ('c : c).
    'a typename -> 'b typename -> 'c typename -> ('a, 'b, 'c) t typename
end

module Make3 (X : Named_intf.S3) :
  S3
  with kind_ a := X.a
   and kind_ b := X.b
   and kind_ c := X.c
   and type ('a : X.a, 'b : X.b, 'c : X.c) t := ('a, 'b, 'c) X.t

module type S4 = sig @@ portable
  kind_ a
  kind_ b
  kind_ c
  kind_ d

  type ('a : a, 'b : b, 'c : c, 'd : d) t : any

  val typename_of_t
    : ('a : a) ('b : b) ('c : c) ('d : d).
    'a typename
    -> 'b typename
    -> 'c typename
    -> 'd typename
    -> ('a, 'b, 'c, 'd) t typename
end

module Make4 (X : Named_intf.S4) :
  S4
  with kind_ a := X.a
   and kind_ b := X.b
   and kind_ c := X.c
   and kind_ d := X.d
   and type ('a : X.a, 'b : X.b, 'c : X.c, 'd : X.d) t := ('a, 'b, 'c, 'd) X.t

module type S5 = sig @@ portable
  kind_ a
  kind_ b
  kind_ c
  kind_ d
  kind_ e

  type ('a : a, 'b : b, 'c : c, 'd : d, 'e : e) t : any

  val typename_of_t
    : ('a : a) ('b : b) ('c : c) ('d : d) ('e : e).
    'a typename
    -> 'b typename
    -> 'c typename
    -> 'd typename
    -> 'e typename
    -> ('a, 'b, 'c, 'd, 'e) t typename
end

module Make5 (X : Named_intf.S5) :
  S5
  with kind_ a := X.a
   and kind_ b := X.b
   and kind_ c := X.c
   and kind_ d := X.d
   and kind_ e := X.e
   and type ('a : X.a, 'b : X.b, 'c : X.c, 'd : X.d, 'e : X.e) t :=
    ('a, 'b, 'c, 'd, 'e) X.t

module Table (X : sig
    type ('a : any) t
  end) : sig
  type t

  val create : int -> t
  val mem : ('a : any). t -> 'a typename -> bool
  val set : ('a : any). t -> 'a typename -> 'a X.t -> unit
  val find : ('a : any). t -> 'a typename -> 'a X.t option
end

(* witness of equality between non applied types *)

module Same_witness_exn_1 (A : S1) (B : S1 with kind_ a := A.a) : sig
  type t = { eq : ('a : A.a). ('a A.t, 'a B.t) Type_equal.t }

  val witness : t
end

module Same_witness_exn_2 (A : S2) (B : S2 with kind_ a := A.a and kind_ b := A.b) : sig
  type t = { eq : ('a : A.a) ('b : A.b). (('a, 'b) A.t, ('a, 'b) B.t) Type_equal.t }

  val witness : t
end

module Same_witness_exn_3
    (A : S3)
    (B : S3 with kind_ a := A.a and kind_ b := A.b and kind_ c := A.c) : sig
  type t =
    { eq :
        ('a : A.a) ('b : A.b) ('c : A.c).
        (('a, 'b, 'c) A.t, ('a, 'b, 'c) B.t) Type_equal.t
    }

  val witness : t
end

module Same_witness_exn_4
    (A : S4)
    (B : S4 with kind_ a := A.a and kind_ b := A.b and kind_ c := A.c and kind_ d := A.d) : sig
  type t =
    { eq :
        ('a : A.a) ('b : A.b) ('c : A.c) ('d : A.d).
        (('a, 'b, 'c, 'd) A.t, ('a, 'b, 'c, 'd) B.t) Type_equal.t
    }

  val witness : t
end

module Same_witness_exn_5
    (A : S5)
    (B : S5
         with kind_ a := A.a
          and kind_ b := A.b
          and kind_ c := A.c
          and kind_ d := A.d
          and kind_ e := A.e) : sig
  type t =
    { eq :
        ('a : A.a) ('b : A.b) ('c : A.c) ('d : A.d) ('e : A.e).
        (('a, 'b, 'c, 'd, 'e) A.t, ('a, 'b, 'c, 'd, 'e) B.t) Type_equal.t
    }

  val witness : t
end

open! Base

module M (X : sig
    type ('a : any) t
  end) =
struct
  module type S = sig
    include Typerepable.S

    val compute : t X.t
  end

  module type S1 = sig
    include Typerepable.S1

    val compute : 'a X.t -> 'a t X.t
  end

  module type S2 = sig
    include Typerepable.S2

    val compute : 'a X.t -> 'b X.t -> ('a, 'b) t X.t
  end

  module type S3 = sig
    include Typerepable.S3

    val compute : 'a X.t -> 'b X.t -> 'c X.t -> ('a, 'b, 'c) t X.t
  end

  module type S4 = sig
    include Typerepable.S4

    val compute : 'a X.t -> 'b X.t -> 'c X.t -> 'd X.t -> ('a, 'b, 'c, 'd) t X.t
  end

  module type S5 = sig
    include Typerepable.S5

    val compute
      :  'a X.t
      -> 'b X.t
      -> 'c X.t
      -> 'd X.t
      -> 'e X.t
      -> ('a, 'b, 'c, 'd, 'e) t X.t
  end
end

module type S = sig
  type ('a : any) t

  include module type of M (struct
      type nonrec ('a : any) t = 'a t
    end)
end

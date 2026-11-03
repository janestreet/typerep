open Basement.Primitives

type ('a : any mod separable) builtin_array = 'a array

open! Base
open Std_internal
open Small_numbers_shim
module Variant_and_record_intf = Variant_and_record_intf

module%template Helper
    (A : Variant_and_record_intf.S
  [@modality portable])
    (B : Variant_and_record_intf.S) =
struct
  type map = { map : ('a : any). 'a A.t -> 'a B.t }

  let map_variant (type variant) { map } (variant : variant A.Variant.t) =
    let map_create = function
      | A.Tag.Args fct -> B.Tag_internal.Args fct
      | A.Tag.Const k -> B.Tag_internal.Const (k ())
    in
    let map_tag tag =
      match tag with
      | A.Variant.Tag tag ->
        let label = A.Tag.label tag in
        let rep = map (A.Tag.traverse tag) in
        let arity = A.Tag.arity tag in
        let args_labels = A.Tag.args_labels tag in
        let index = A.Tag.index tag in
        let ocaml_repr = A.Tag.ocaml_repr tag in
        let tyid = A.Tag.tyid tag in
        let create = map_create (A.Tag.create tag) in
        B.Variant_internal.Tag
          (B.Tag.internal_use_only
             { B.Tag_internal.label
             ; rep
             ; arity
             ; args_labels
             ; index
             ; ocaml_repr
             ; tyid
             ; create
             })
    in
    let typename = A.Variant.typename_of_t variant in
    let polymorphic = A.Variant.is_polymorphic variant in
    let tags =
      Iarray.init (A.Variant.length variant) ~f:(fun index ->
        map_tag (A.Variant.tag variant index))
    in
    let value (a : variant) =
      match A.Variant.value variant a with
      | A.Variant.Value (atag, a) ->
        (fun (type args : any) (atag : (variant, args) A.Tag.t) (a : unit -> args) ->
          let (B.Variant_internal.Tag btag) = tags.:(A.Tag.index atag) in
          (fun (type ex : any) (btag : (variant, ex) B.Tag.t) ->
            let Type_equal.T =
              Typename.same_witness_exn (A.Tag.tyid atag) (B.Tag.tyid btag)
            in
            let btag = (btag : (variant, args) B.Tag.t) in
            B.Variant_internal.Value (btag, a))
            btag)
          atag
          a
    in
    B.Variant.internal_use_only { B.Variant_internal.typename; tags; polymorphic; value }
  ;;

  let map_record (type record : any) { map } (record : record A.Record.t) =
    let typename = A.Record.typename_of_t record in
    let has_double_array_tag = A.Record.has_double_array_tag record in
    let fields =
      Iarray.init (A.Record.length record) ~f:(fun index ->
        match A.Record.field record index with
        | A.Record.Field field ->
          let label = A.Field.label field in
          let rep = map (A.Field.traverse field) in
          let index = A.Field.index field in
          let is_mutable = A.Field.is_mutable field in
          let tyid = A.Field.tyid field in
          let get = A.Field.get field in
          B.Record_internal.Field
            (B.Field.internal_use_only
               { B.Field_internal.label; rep; index; is_mutable; tyid; get }))
    in
    let create { B.Record_internal.get } =
      let get (type a : any) (afield : (_, a) A.Field.t) =
        match fields.:(A.Field.index afield) with
        | B.Record_internal.Field bfield ->
          (fun (type ex : any) (bfield : (record, ex) B.Field.t) ->
            let Type_equal.T =
              Typename.same_witness_exn (A.Field.tyid afield) (B.Field.tyid bfield)
            in
            let bfield = (bfield : (record, a) B.Field.t) in
            get bfield)
            bfield [@nontail]
      in
      A.Record.create record { A.Record.get } [@nontail]
    in
    B.Record.internal_use_only
      { B.Record_internal.typename; fields; has_double_array_tag; create }
  ;;

  let map_tuple_l (type tuple) { map } (tuple : tuple A.Tuple_l.t) =
    let map_element subexp =
      match subexp with
      | A.Tuple_l.Element subexp ->
        let label = A.Element.label subexp in
        let rep = map (A.Element.traverse subexp) in
        let index = A.Element.index subexp in
        let tyid = A.Element.tyid subexp in
        let get = A.Element.get subexp in
        B.Tuple_l_internal.Element
          (B.Element.internal_use_only
             { B.Element_internal.label; rep; index; tyid; get })
    in
    let typename = A.Tuple_l.typename_of_t tuple in
    let elements =
      Iarray.init (A.Tuple_l.length tuple) ~f:(fun index ->
        map_element (A.Tuple_l.element tuple index))
    in
    let create { B.Tuple_l_internal.get } =
      let get (type a : any) (aelement : (_, a) A.Element.t) =
        match elements.:(A.Element.index aelement) with
        | B.Tuple_l_internal.Element belement ->
          (fun (type ex : any) (belement : (tuple, ex) B.Element.t) ->
            let Type_equal.T =
              Typename.same_witness_exn
                (A.Element.tyid aelement)
                (B.Element.tyid belement)
            in
            let belement = (belement : (tuple, a) B.Element.t) in
            get belement)
            belement [@nontail]
      in
      A.Tuple_l.create tuple { A.Tuple_l.get } [@nontail]
    in
    B.Tuple_l.internal_use_only { B.Tuple_l_internal.typename; elements; create }
  ;;

  let map_tuple_l_u (type tuple : any) { map } (tuple : tuple A.Tuple_l_u.t) =
    match tuple with
    | T2 { fields; t1; t2; get1; get2; typename } ->
      let fields =
        Iarray.map fields ~f:(fun { label; index } ->
          { B.Tuple_l_u_internal.label; index })
      in
      B.Tuple_l_u.T2 { fields; t1 = map t1; t2 = map t2; get1; get2; typename }
    | T3 { fields; t1; t2; t3; get1; get2; get3; typename } ->
      let fields =
        Iarray.map fields ~f:(fun { label; index } ->
          { B.Tuple_l_u_internal.label; index })
      in
      B.Tuple_l_u.T3
        { fields; t1 = map t1; t2 = map t2; t3 = map t3; get1; get2; get3; typename }
    | T4 { fields; t1; t2; t3; t4; get1; get2; get3; get4; typename } ->
      let fields =
        Iarray.map fields ~f:(fun { label; index } ->
          { B.Tuple_l_u_internal.label; index })
      in
      B.Tuple_l_u.T4
        { fields
        ; t1 = map t1
        ; t2 = map t2
        ; t3 = map t3
        ; t4 = map t4
        ; get1
        ; get2
        ; get3
        ; get4
        ; typename
        }
    | T5 { fields; t1; t2; t3; t4; t5; get1; get2; get3; get4; get5; typename } ->
      let fields =
        Iarray.map fields ~f:(fun { label; index } ->
          { B.Tuple_l_u_internal.label; index })
      in
      B.Tuple_l_u.T5
        { fields
        ; t1 = map t1
        ; t2 = map t2
        ; t3 = map t3
        ; t4 = map t4
        ; t5 = map t5
        ; get1
        ; get2
        ; get3
        ; get4
        ; get5
        ; typename
        }
  ;;
end

module type Named = sig
  type ('a : any) computation

  module Context : sig
    type t

    val create : unit -> t
  end

  type ('a : any) t

  val init : ('a : any). Context.t -> 'a Typename.t -> 'a t
  val get_wip_computation : ('a : any). 'a t -> 'a computation
  val set_final_computation : ('a : any). 'a t -> 'a computation -> 'a computation
  val share : ('a : any). 'a Typerep.t -> bool
end

module type Computation = sig
  type ('a : any) t

  include Variant_and_record_intf.S with type ('a : any) t := 'a t

  val int : int t
  val int8 : int8 t
  val int8_u : int8# t
  val int16 : int16 t
  val int16_u : int16# t
  val int32 : int32 t
  val int32_u : Int32_u.t t
  val int64 : int64 t
  val int64_u : Int64_u.t t
  val nativeint : nativeint t
  val nativeint_u : Nativeint_u.t t
  val char : char t
  val float32 : float32 t
  val float32_u : float32_u t
  val float : float t
  val float_u : float# t
  val string : string t
  val bytes : bytes t
  val bool : bool t
  val unit : unit t
  val option : ('a : value_or_null). 'a t -> 'a option t
  val or_null : ('a : value). 'a t -> 'a or_null t
  val list : ('a : value_or_null). 'a t -> 'a list t
  val array : ('a : any mod separable). 'a Typerep.Kind.t -> 'a t -> 'a builtin_array t
  val lazy_t : ('a : value). 'a t -> 'a lazy_t t
  val ref_ : ('a : value_or_null). 'a t -> 'a ref t

  val function_
    : ('a : any) ('b : any).
    #('a Typerep.Kind.t * 'b Typerep.Kind.t) -> 'a t -> 'b t -> ('a -> 'b) t

  val tuple2 : ('a : value_or_null) ('b : value_or_null). 'a t -> 'b t -> ('a * 'b) t

  val tuple3
    : ('a : value_or_null) ('b : value_or_null) ('c : value_or_null).
    'a t -> 'b t -> 'c t -> ('a * 'b * 'c) t

  val tuple4
    : ('a : value_or_null) ('b : value_or_null) ('c : value_or_null) ('d : value_or_null).
    'a t -> 'b t -> 'c t -> 'd t -> ('a * 'b * 'c * 'd) t

  val tuple5
    : ('a : value_or_null) ('b : value_or_null) ('c : value_or_null) ('d : value_or_null)
      ('e : value_or_null).
    'a t -> 'b t -> 'c t -> 'd t -> 'e t -> ('a * 'b * 'c * 'd * 'e) t

  val tuple2_u
    : ('a : any) ('b : any).
    #('a Typerep.Kind.t * 'b Typerep.Kind.t) -> 'a t -> 'b t -> #('a * 'b) t

  val tuple3_u
    : ('a : any) ('b : any) ('c : any).
    #('a Typerep.Kind.t * 'b Typerep.Kind.t * 'c Typerep.Kind.t)
    -> 'a t
    -> 'b t
    -> 'c t
    -> #('a * 'b * 'c) t

  val tuple4_u
    : ('a : any) ('b : any) ('c : any) ('d : any).
    #('a Typerep.Kind.t * 'b Typerep.Kind.t * 'c Typerep.Kind.t * 'd Typerep.Kind.t)
    -> 'a t
    -> 'b t
    -> 'c t
    -> 'd t
    -> #('a * 'b * 'c * 'd) t

  val tuple5_u
    : ('a : any) ('b : any) ('c : any) ('d : any) ('e : any).
    #('a Typerep.Kind.t
     * 'b Typerep.Kind.t
     * 'c Typerep.Kind.t
     * 'd Typerep.Kind.t
     * 'e Typerep.Kind.t)
    -> 'a t
    -> 'b t
    -> 'c t
    -> 'd t
    -> 'e t
    -> #('a * 'b * 'c * 'd * 'e) t

  val tuple_l : ('a : value). 'a Tuple_l.t -> 'a t
  val tuple_l_u : ('a : any). 'a Tuple_l_u.t -> 'a t
  val record : ('a : value). 'a Record.t -> 'a t
  val record_u : ('a : any). 'a Record.t -> 'a t
  val variant : ('a : value). 'a Variant.t -> 'a t

  module Named : Named with type ('a : any) computation := 'a t
end

(* special functor application for computation as closure of the form [a -> b] *)
module Make_named_for_closure (X : sig
    type ('a : any) input
    type ('a : any) output
    type ('a : any) t = 'a input -> 'a output
  end) =
struct
  module Context = struct
    type t = unit

    let create = ignore
  end

  type ('a : any) t =
    { runtime_dereference : 'a X.t
    ; runtime_reference : 'a X.t ref
    ; compiletime_dereference : 'a X.t option ref
    }

  exception Undefined of string

  let init () name =
    let path = Typename.Uid.name (Typename.uid name) in
    let r = ref (fun _ -> raise (Undefined path)) in
    { runtime_dereference = (fun input -> !r input)
    ; runtime_reference = r
    ; compiletime_dereference = ref None
    }
  ;;

  let get_wip_computation shared =
    match shared.compiletime_dereference.contents with
    | Some clos -> clos
    | None -> shared.runtime_dereference
  ;;

  let set_final_computation shared computation =
    let compiletime_dereference = shared.compiletime_dereference in
    match compiletime_dereference.contents with
    | Some _ -> assert false
    | None ->
      if Base.phys_equal shared.runtime_dereference computation then assert false;
      compiletime_dereference := Some computation;
      shared.runtime_reference := computation;
      computation
  ;;

  let share _ = true
end

module Ident = struct
  type t =
    { name : string
    ; implements : Typename.Uid.t -> bool
    }

  exception Broken_dependency of string

  let check_dependencies name required =
    match required with
    | [] -> fun _ -> ()
    | _ ->
      fun uid ->
        List.iter
          ~f:(fun { name = name'; implements } ->
            if not (implements uid)
            then (
              (* something is wrong with the set up, this is an error during the
                 initialization of the program, we rather fail with a human readable
                 output *)
              let message =
                Printf.sprintf
                  "Type_generic %S requires %S for uid %S\n"
                  name
                  name'
                  (Typename.Uid.name uid)
              in
              Stdlib.prerr_endline message;
              raise (Broken_dependency message)))
          required
  ;;
end

(* Extending an existing generic *)
module type Extending = sig
  type ('a : any) t

  val ident : Ident.t

  (* generic_ident * typename or info *)
  exception Not_implemented of string * string

  include Type_generic_intf.S with type ('a : any) t := 'a t

  val register0 : (module S) -> unit
  val register1 : (module S1) -> unit
  val register2 : (module S2) -> unit
  val register3 : (module S3) -> unit
  val register4 : (module S4) -> unit
  val register5 : (module S5) -> unit

  (* special less scary type when the type has no parameters *)
  val register : 'a Typerep.t -> 'a t -> unit

  (* Essentially because we cannot talk about a variable of kind * -> k val register1 : 'a
     't Typerep.t -> ('a computation -> 'a 't computation) -> unit ...
  *)
end

(* Implementing a new generic *)
module type S_implementation = sig
  include Extending

  (* raise using the current ident *)
  val raise_not_implemented : string -> 'a

  type implementation = { generic : 'a. 'a Typerep.t -> 'a t }

  (* This function allows you more control on what you want to do
  *)
  val find_extended_implementation
    : ('a : any).
    implementation -> 'a Typerep.Named.t -> 'a t option
end

module type S = sig
  include Extending

  val of_typerep : ('a : any). 'a Typerep.t -> [ `generic of 'a t ]

  module Computation : Computation with type ('a : any) t = 'a t
end

module Make_S_implementation (X : sig
    type ('a : any) t

    val name : string
    val required : Ident.t list
  end) : S_implementation with type ('a : any) t = 'a X.t = struct
  type ('a : any) t = 'a X.t
  type ('a : any) computation = 'a t

  include Type_generic_intf.M (struct
      type ('a : any) t = 'a computation
    end)

  (* we do not use core since we are earlier in the dependencies graph *)
  module Uid_table = struct
    let create size = Hashtbl.create (module Typename.Uid) ~size

    let find table key =
      if Lazy.is_val table
      then (
        let table = Lazy.force table in
        Hashtbl.find table key)
      else None
    ;;

    let check_dependencies = Ident.check_dependencies X.name X.required

    let replace table key value =
      check_dependencies key;
      Hashtbl.set (Lazy.force table) ~key ~data:value
    ;;

    let mem table key =
      if Lazy.is_val table
      then (
        let table = Lazy.force table in
        Hashtbl.mem table key)
      else false
    ;;
  end

  let size = 256
  let table0 = lazy (Uid_table.create size)
  let table1 = lazy (Uid_table.create size)
  let table2 = lazy (Uid_table.create size)
  let table3 = lazy (Uid_table.create size)
  let table4 = lazy (Uid_table.create size)
  let table5 = lazy (Uid_table.create size)

  let is_registered uid =
    Uid_table.mem table0 uid
    || Uid_table.mem table1 uid
    || Uid_table.mem table2 uid
    || Uid_table.mem table3 uid
    || Uid_table.mem table4 uid
    || Uid_table.mem table5 uid
  ;;

  let ident = { Ident.name = X.name; implements = is_registered }

  module Find0 (T : Typerep.Named.T0) : sig
    val compute : unit -> T.named computation option
  end = struct
    let compute () =
      match Uid_table.find table0 (Typename.uid T.typename_of_t) with
      | None -> None
      | Some rep ->
        let module S = (val rep : S) in
        let witness = Typename.same_witness_exn S.typename_of_t T.typename_of_named in
        let module%template L =
          Type_equal.Lift [@kind any] (struct
            type ('a : any) t = 'a computation
          end)
        in
        Some (Type_equal.conv (L.lift witness) S.compute)
    ;;
  end

  module Find1 (T : Typerep.Named.T1) : sig
    val compute : unit -> (T.a computation -> T.a T.named computation) option
  end = struct
    let compute () =
      match Uid_table.find table1 (Typename.uid T.typename_of_t) with
      | None -> None
      | Some rep ->
        let module S1 = (val rep : S1) in
        let module Conv =
          Typename.Same_witness_exn_1
            (struct
              kind_ a = value

              type ('a : a) t = 'a S1.t

              let typename_of_t = S1.typename_of_t
            end)
            (struct
              type ('a : value) t = 'a T.named

              let typename_of_t = T.typename_of_named
            end)
        in
        let module%template L =
          Type_equal.Lift [@kind any] (struct
            type ('a : any) t = T.a computation -> 'a computation
          end)
        in
        Some (Type_equal.conv (L.lift Conv.(witness.eq)) S1.compute)
    ;;
  end

  module Find2 (T : Typerep.Named.T2) : sig
    val compute
      :  unit
      -> (T.a computation -> T.b computation -> (T.a, T.b) T.named computation) option
  end = struct
    let compute () =
      match Uid_table.find table2 (Typename.uid T.typename_of_t) with
      | None -> None
      | Some rep ->
        let module S2 = (val rep : S2) in
        let module Conv =
          Typename.Same_witness_exn_2
            (struct
              kind_ a = value
              kind_ b = value

              type ('a : a, 'b : b) t = ('a, 'b) S2.t

              let typename_of_t = S2.typename_of_t
            end)
            (struct
              type ('a : value, 'b : value) t = ('a, 'b) T.named

              let typename_of_t = T.typename_of_named
            end)
        in
        let module%template L =
          Type_equal.Lift [@kind any] (struct
            type ('a : any) t = T.a computation -> T.b computation -> 'a computation
          end)
        in
        Some (Type_equal.conv (L.lift Conv.(witness.eq)) S2.compute)
    ;;
  end

  module Find3 (T : Typerep.Named.T3) : sig
    val compute
      :  unit
      -> (T.a computation
          -> T.b computation
          -> T.c computation
          -> (T.a, T.b, T.c) T.named computation)
           option
  end = struct
    let compute () =
      match Uid_table.find table3 (Typename.uid T.typename_of_t) with
      | None -> None
      | Some rep ->
        let module S3 = (val rep : S3) in
        let module Conv =
          Typename.Same_witness_exn_3
            (struct
              kind_ a = value
              kind_ b = value
              kind_ c = value

              type ('a : a, 'b : b, 'c : c) t = ('a, 'b, 'c) S3.t

              let typename_of_t = S3.typename_of_t
            end)
            (struct
              type ('a : value, 'b : value, 'c : value) t = ('a, 'b, 'c) T.named

              let typename_of_t = T.typename_of_named
            end)
        in
        let module%template L =
          Type_equal.Lift [@kind any] (struct
            type ('a : any) t =
              T.a computation -> T.b computation -> T.c computation -> 'a computation
          end)
        in
        Some (Type_equal.conv (L.lift Conv.(witness.eq)) S3.compute)
    ;;
  end

  module Find4 (T : Typerep.Named.T4) : sig
    val compute
      :  unit
      -> (T.a computation
          -> T.b computation
          -> T.c computation
          -> T.d computation
          -> (T.a, T.b, T.c, T.d) T.named computation)
           option
  end = struct
    let compute () =
      match Uid_table.find table4 (Typename.uid T.typename_of_t) with
      | None -> None
      | Some rep ->
        let module S4 = (val rep : S4) in
        let module Conv =
          Typename.Same_witness_exn_4
            (struct
              kind_ a = value
              kind_ b = value
              kind_ c = value
              kind_ d = value

              type ('a : a, 'b : b, 'c : c, 'd : d) t = ('a, 'b, 'c, 'd) S4.t

              let typename_of_t = S4.typename_of_t
            end)
            (struct
              type ('a : value, 'b : value, 'c : value, 'd : value) t =
                ('a, 'b, 'c, 'd) T.named

              let typename_of_t = T.typename_of_named
            end)
        in
        let module%template L =
          Type_equal.Lift [@kind any] (struct
            type ('a : any) t =
              T.a computation
              -> T.b computation
              -> T.c computation
              -> T.d computation
              -> 'a computation
          end)
        in
        Some (Type_equal.conv (L.lift Conv.(witness.eq)) S4.compute)
    ;;
  end

  module Find5 (T : Typerep.Named.T5) : sig
    val compute
      :  unit
      -> (T.a computation
          -> T.b computation
          -> T.c computation
          -> T.d computation
          -> T.e computation
          -> (T.a, T.b, T.c, T.d, T.e) T.named computation)
           option
  end = struct
    let compute () =
      match Uid_table.find table5 (Typename.uid T.typename_of_t) with
      | None -> None
      | Some rep ->
        let module S5 = (val rep : S5) in
        let module Conv =
          Typename.Same_witness_exn_5
            (struct
              kind_ a = value
              kind_ b = value
              kind_ c = value
              kind_ d = value
              kind_ e = value

              type ('a : a, 'b : b, 'c : c, 'd : d, 'e : e) t = ('a, 'b, 'c, 'd, 'e) S5.t

              let typename_of_t = S5.typename_of_t
            end)
            (struct
              type ('a : value, 'b : value, 'c : value, 'd : value, 'e : value) t =
                ('a, 'b, 'c, 'd, 'e) T.named

              let typename_of_t = T.typename_of_named
            end)
        in
        let module%template L =
          Type_equal.Lift [@kind any] (struct
            type ('a : any) t =
              T.a computation
              -> T.b computation
              -> T.c computation
              -> T.d computation
              -> T.e computation
              -> 'a computation
          end)
        in
        Some (Type_equal.conv (L.lift Conv.(witness.eq)) S5.compute)
    ;;
  end

  let unit = Typename.static

  let register0 compute =
    let module S = (val compute : S) in
    let uid = Typename.uid S.typename_of_t in
    Uid_table.replace table0 uid compute
  ;;

  let register1 compute =
    let module S1 = (val compute : S1) in
    let uid = Typename.uid (S1.typename_of_t unit) in
    Uid_table.replace table1 uid compute
  ;;

  let register2 compute =
    let module S2 = (val compute : S2) in
    let uid = Typename.uid (S2.typename_of_t unit unit) in
    Uid_table.replace table2 uid compute
  ;;

  let register3 compute =
    let module S3 = (val compute : S3) in
    let uid = Typename.uid (S3.typename_of_t unit unit unit) in
    Uid_table.replace table3 uid compute
  ;;

  let register4 compute =
    let module S4 = (val compute : S4) in
    let uid = Typename.uid (S4.typename_of_t unit unit unit unit) in
    Uid_table.replace table4 uid compute
  ;;

  let register5 compute =
    let module S5 = (val compute : S5) in
    let uid = Typename.uid (S5.typename_of_t unit unit unit unit unit) in
    Uid_table.replace table5 uid compute
  ;;

  let register (type a) typerep_of_a compute =
    let module S = struct
      type t = a

      let typename_of_t = Typerep.typename_of_t typerep_of_a
      let typerep_of_t = typerep_of_a
      let compute = compute
    end
    in
    register0 (module S : S)
  ;;

  (* IMPLEMENTATION *)

  type implementation = { generic : 'a. 'a Typerep.t -> 'a computation }

  let find_extended_implementation (type a : any) aux = function
    | Typerep.Named.T0 rep ->
      let module T = (val rep : Typerep.Named.T0 with type t = a) in
      let module Custom = Find0 (T) in
      (match Custom.compute () with
       | Some custom ->
         let Type_equal.T = T.witness in
         Some (custom : a computation)
       | None -> None)
    | Typerep.Named.T1 rep ->
      let module T = (val rep : Typerep.Named.T1 with type t = a) in
      let module Custom = Find1 (T) in
      (match Custom.compute () with
       | Some custom ->
         let custom = (custom (aux.generic T.a) : T.a T.named computation) in
         let Type_equal.T = T.witness in
         Some (custom : a computation)
       | None -> None)
    | Typerep.Named.T2 rep ->
      let module T = (val rep : Typerep.Named.T2 with type t = a) in
      let module Custom = Find2 (T) in
      (match Custom.compute () with
       | Some custom ->
         let custom =
           (custom (aux.generic T.a) (aux.generic T.b) : (T.a, T.b) T.named computation)
         in
         let Type_equal.T = T.witness in
         Some (custom : a computation)
       | None -> None)
    | Typerep.Named.T3 rep ->
      let module T = (val rep : Typerep.Named.T3 with type t = a) in
      let module Custom = Find3 (T) in
      (match Custom.compute () with
       | Some custom ->
         let custom =
           (custom (aux.generic T.a) (aux.generic T.b) (aux.generic T.c)
            : (T.a, T.b, T.c) T.named computation)
         in
         let Type_equal.T = T.witness in
         Some (custom : a computation)
       | None -> None)
    | Typerep.Named.T4 rep ->
      let module T = (val rep : Typerep.Named.T4 with type t = a) in
      let module Custom = Find4 (T) in
      (match Custom.compute () with
       | Some custom ->
         let custom =
           (custom (aux.generic T.a) (aux.generic T.b) (aux.generic T.c) (aux.generic T.d)
            : (T.a, T.b, T.c, T.d) T.named computation)
         in
         let Type_equal.T = T.witness in
         Some (custom : a computation)
       | None -> None)
    | Typerep.Named.T5 rep ->
      let module T = (val rep : Typerep.Named.T5 with type t = a) in
      let module Custom = Find5 (T) in
      (match Custom.compute () with
       | Some custom ->
         let custom =
           (custom
              (aux.generic T.a)
              (aux.generic T.b)
              (aux.generic T.c)
              (aux.generic T.d)
              (aux.generic T.e)
            : (T.a, T.b, T.c, T.d, T.e) T.named computation)
         in
         let Type_equal.T = T.witness in
         Some (custom : a computation)
       | None -> None)
  ;;

  exception Not_implemented of string * string

  let raise_not_implemented string = raise (Not_implemented (X.name, string))
end

module Make (X : sig
    type ('a : any) t

    val name : string
    val required : Ident.t list

    include Computation with type ('a : any) t := 'a t
  end) =
struct
  module Computation = X
  include Make_S_implementation (X)

  module Memo = Typename.Table (struct
      type ('a : any) t = 'a X.Named.t
    end)

  module Helper = Helper (Typerep) (Computation)

  let of_typerep rep =
    let context = X.Named.Context.create () in
    let memo_table = Memo.create 32 in
    let rec of_typerep : type (a : any). a Typerep.t -> a t = function
      | Typerep.Int -> X.int
      | Typerep.Int8 -> X.int8
      | Typerep.Int8_u -> X.int8_u
      | Typerep.Int16 -> X.int16
      | Typerep.Int16_u -> X.int16_u
      | Typerep.Int32 -> X.int32
      | Typerep.Int32_u -> X.int32_u
      | Typerep.Int64 -> X.int64
      | Typerep.Int64_u -> X.int64_u
      | Typerep.Nativeint -> X.nativeint
      | Typerep.Nativeint_u -> X.nativeint_u
      | Typerep.Char -> X.char
      | Typerep.Float32 -> X.float32
      | Typerep.Float32_u -> X.float32_u
      | Typerep.Float -> X.float
      | Typerep.Float_u -> X.float_u
      | Typerep.String -> X.string
      | Typerep.Bytes -> X.bytes
      | Typerep.Bool -> X.bool
      | Typerep.Unit -> X.unit
      | Typerep.Option rep -> X.option (of_typerep rep)
      | Typerep.Or_null rep -> X.or_null (of_typerep rep)
      | Typerep.List rep -> X.list (of_typerep rep)
      | Typerep.Array rep -> X.array (Typerep.kind rep) (of_typerep rep)
      | Typerep.Lazy rep -> X.lazy_t (of_typerep rep)
      | Typerep.Ref rep -> X.ref_ (of_typerep rep)
      | Typerep.Function (dom, rng) ->
        X.function_
          #(Typerep.kind dom, Typerep.kind rng)
          (of_typerep dom)
          (of_typerep rng)
      | Typerep.Tuple tuple ->
        (* do NOT write [X.tuple2 (of_typerep a) (of_typerep b)] because of_typerep can
           contain a side effect and [a] should be executed before [b] *)
        (match tuple with
         | Typerep.Tuple.T2 (a, b) ->
           let ra = of_typerep a in
           let rb = of_typerep b in
           X.tuple2 ra rb
         | Typerep.Tuple.T3 (a, b, c) ->
           let ra = of_typerep a in
           let rb = of_typerep b in
           let rc = of_typerep c in
           X.tuple3 ra rb rc
         | Typerep.Tuple.T4 (a, b, c, d) ->
           let ra = of_typerep a in
           let rb = of_typerep b in
           let rc = of_typerep c in
           let rd = of_typerep d in
           X.tuple4 ra rb rc rd
         | Typerep.Tuple.T5 (a, b, c, d, e) ->
           let ra = of_typerep a in
           let rb = of_typerep b in
           let rc = of_typerep c in
           let rd = of_typerep d in
           let re = of_typerep e in
           X.tuple5 ra rb rc rd re)
      | Typerep.Tuple_u tuple ->
        (match tuple with
         | Typerep.Tuple_u.T2 (a, b) ->
           let ka = Typerep.kind a in
           let kb = Typerep.kind b in
           let ra = of_typerep a in
           let rb = of_typerep b in
           X.tuple2_u #(ka, kb) ra rb
         | Typerep.Tuple_u.T3 (a, b, c) ->
           let ka = Typerep.kind a in
           let kb = Typerep.kind b in
           let kc = Typerep.kind c in
           let ra = of_typerep a in
           let rb = of_typerep b in
           let rc = of_typerep c in
           X.tuple3_u #(ka, kb, kc) ra rb rc
         | Typerep.Tuple_u.T4 (a, b, c, d) ->
           let ka = Typerep.kind a in
           let kb = Typerep.kind b in
           let kc = Typerep.kind c in
           let kd = Typerep.kind d in
           let ra = of_typerep a in
           let rb = of_typerep b in
           let rc = of_typerep c in
           let rd = of_typerep d in
           X.tuple4_u #(ka, kb, kc, kd) ra rb rc rd
         | Typerep.Tuple_u.T5 (a, b, c, d, e) ->
           let ka = Typerep.kind a in
           let kb = Typerep.kind b in
           let kc = Typerep.kind c in
           let kd = Typerep.kind d in
           let ke = Typerep.kind e in
           let ra = of_typerep a in
           let rb = of_typerep b in
           let rc = of_typerep c in
           let rd = of_typerep d in
           let re = of_typerep e in
           X.tuple5_u #(ka, kb, kc, kd, ke) ra rb rc rd re)
      | Typerep.Tuple_l tuple_l ->
        X.tuple_l (Helper.map_tuple_l { Helper.map = of_typerep } tuple_l)
      | Typerep.Tuple_l_u tuple_l_u ->
        X.tuple_l_u (Helper.map_tuple_l_u { Helper.map = of_typerep } tuple_l_u)
      | Typerep.Record record ->
        X.record (Helper.map_record { Helper.map = of_typerep } record)
      | Typerep.Record_u record ->
        X.record_u (Helper.map_record { Helper.map = of_typerep } record)
      | Typerep.Variant variant ->
        X.variant (Helper.map_variant { Helper.map = of_typerep } variant)
      | Typerep.Named (named, content) ->
        let typename = Typerep.Named.typename_of_t named in
        (match Memo.find memo_table typename with
         | Some shared -> X.Named.get_wip_computation shared
         | None ->
           (match find_extended_implementation { generic = of_typerep } named with
            | Some computation -> computation
            | None ->
              (match content with
               | Second _ ->
                 let name = Typename.Uid.name (Typename.uid typename) in
                 raise_not_implemented name
               | First content ->
                 let content = Portable_lazy.force content in
                 if X.Named.share content
                 then (
                   let shared = X.Named.init context typename in
                   Memo.set memo_table typename shared;
                   let computation = of_typerep content in
                   X.Named.set_final_computation shared computation)
                 else of_typerep content)))
    in
    let computation = of_typerep rep in
    `generic computation
  ;;
end

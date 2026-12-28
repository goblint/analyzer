open GoblintCil

let create_var name typ = Cilfacade.create_var @@ makeGlobalVar name typ

let single ~name ~typ =
  let vi = lazy (create_var name typ) in
  fun () ->
    Lazy.force vi

module type VarinfoMap =
sig
  type t
  type marshal
  val to_varinfo : t -> varinfo
  val unmarshal: marshal option -> unit
  val marshal: unit -> marshal
  val bindings: unit -> (t * varinfo) list
end

module type G =
sig
  include Hashtbl.HashedType
  val name_varinfo: t -> string
  val typ: t -> typ
end

module type H =
sig
  include G
  val describe_varinfo: varinfo -> t -> string
end

module Make (X: G) =
struct
  (* Mapping from X.t to varinfo *)
  module XH = Hashtbl.Make (X)

  type t = X.t
  type marshal = varinfo XH.t

  let size = 113
  let xh = ref (XH.create size)

  let store x vi =
    XH.replace !xh x vi

  let to_varinfo_helper create_f store_f x =
    try
      XH.find !xh x
    with Not_found ->
      let vi = create_f x in
      store_f x vi;
      vi

  let create x = create_var (X.name_varinfo x) (X.typ x)

  let to_varinfo x =
    to_varinfo_helper create store x

  let marshal () = !xh

  let unmarshal = Option.iter ((:=) xh)
  let bindings () = List.of_seq (XH.to_seq !xh)
end

module type Custom =
sig
  include H
  val create_varinfo: t -> varinfo
end

(* module to maintain bidirectional mappings between some type t and varinfo.
   Provides a way to add a description shown to the user for varinfos, based on the associated object of type t.
*)
module BiVarinfoMap =
struct

  module type S =
  sig
    include VarinfoMap
    val from_varinfo: varinfo -> t option
    val mem_varinfo: varinfo -> bool
    val describe_varinfo: varinfo -> t -> string
    val reset: unit -> unit
  end

  (* Collection of all BiVarinfo mappings.
     This collection is queried by functions that output varinfos that might occur in such a mapping. *)
  module Collection =
  struct

    let mappings: (module S) list ref = ref []

    let mem_varinfo (v: varinfo) =
      List.exists (fun (module M: S) -> M.mem_varinfo v) !mappings

    (** Provides a description to be printed with the varinfo *)
    let describe_varinfo (v: varinfo) =
      match List.find_opt (fun (module M: S) -> M.mem_varinfo v) !mappings with
      | None -> failwith "Not a rich varinfo!"
      | Some m ->
        let module Map = (val m) in
        match Map.from_varinfo v with
        | Some x -> Map.describe_varinfo v x
        | None -> failwith "Element not found in mapping that claimed to contain it."

    let register_mapping (m) =
      mappings := m::!mappings
  end

  (** For technical resaons, this functor cannot register the module it creates in [Collection] itself.
      Thus this functor is private to this file, and should only be used through the [Make] defined below. *)
  module PrivateMake (X: Custom) =
  struct
    module M = Make(X)
    (* Mapping from varinfo to X.t *)
    module VH = Hashtbl.Make (CilType.Varinfo)
    type t = M.t
    type marshal = M.marshal * t VH.t
    let vh = ref (VH.create 113)

    (** Avoid confusing elements whose varinfos have the same [vid] due to a hash collision. *)
    let rec avoid_collision vi =
      if VH.mem !vh vi then
        avoid_collision {vi with vid = vi.vid - 1}
      else
        vi

    let to_varinfo x =
      let create_f x = avoid_collision (X.create_varinfo x) in
      let store_f x vi =
        M.store x vi;
        VH.replace !vh vi x
      in
      M.to_varinfo_helper create_f store_f x

    let from_varinfo vi =
      VH.find_opt !vh vi

    let mem_varinfo v =
      VH.mem !vh v

    let describe_varinfo v x =
      X.describe_varinfo v x

    let marshal () =
      M.marshal (), !vh

    let unmarshal = function
      | Some (xh_loaded, vh_loaded) ->
        M.unmarshal (Some xh_loaded);
        vh := vh_loaded
      | None -> ()

    let bindings = M.bindings

    let reset () =
      M.XH.reset !M.xh;
      VH.reset !vh
  end

  (** Create a BiVarinfoMap and register it in the collection *)
  module MakeCustom (X: Custom) =
  struct
    module BiVarinfoMap = PrivateMake(X)
    include BiVarinfoMap
    let () =
      let m = (module BiVarinfoMap: S) in
      Collection.register_mapping m;
  end

  module Make (X: H) =
    MakeCustom (struct
      include X
      let create_varinfo x = create_var (name_varinfo x) (typ x)
    end)
end

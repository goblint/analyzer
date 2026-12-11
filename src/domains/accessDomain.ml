(** Domain for memory accesses. *)

open GoblintCil.Pretty

module Event =
struct
  include Printable.StdLeaf
  type t = {
    var_opt: CilType.Varinfo.t option; (** Access varinfo (unknown if None). *)
    offs_opt: CilType.Offset.t option; (** Access offset (unknown if None). *)
    kind: AccessKind.t;
    atomic: bool;
  } [@@deriving eq, ord, hash]

  let name () = "accessevent"

  let pretty () ({var_opt; offs_opt; kind; atomic}: t) =
    dprintf "{var_opt=%a, offs_opt=%a; kind=%a; atomic=%B}" (docOpt (CilType.Varinfo.pretty ())) var_opt (docOpt (CilType.Offset.pretty ())) offs_opt AccessKind.pretty kind atomic

  include Printable.SimplePretty (
    struct
      type nonrec t = t
      let pretty = pretty
    end
    )
end

module EventSet = SetDomain.ToppedSet (Event) (struct let topname = "All accesses" end)

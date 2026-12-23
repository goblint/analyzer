(** Domain for memory accesses. *)

open GoblintCil.Pretty

(** Per-element locks held at an access, from the symbolic locks analysis: the offsets of the accessed part and of the
    lock in the same element, e.g., an instance of a struct that contains a lock for its fields, and whether the lock
    is held exclusively, i.e., not an rwlock held for reading. A must set. *)
module PerElementLocks = SetDomain.Reverse (SetDomain.ToppedSet (Printable.Prod3 (CilType.Offset) (CilType.Offset) (BoolDomain.Bool)) (struct let topname = "All" end))

module Event =
struct
  include Printable.StdLeaf
  type t = {
    var_opt: CilType.Varinfo.t option; (** Access varinfo (unknown if None). *)
    offs_opt: CilType.Offset.t option; (** Access offset (unknown if None). *)
    kind: AccessKind.t;
    atomic: bool;
    multi: bool; (** Whether the program may be multi-threaded at the access. *)
    locks: LockDomain.MustLockset.t; (** Globally unique locks held exclusively at the access. *)
    read_locks: LockDomain.MustLockset.t; (** Globally unique locks held in read or exclusive mode at the access. *)
    per_element: PerElementLocks.t; (** Per-element locks held exclusively at the access. *)
  } [@@deriving eq, ord, hash]

  let name () = "accessevent"

  let pretty () ({var_opt; offs_opt; kind; atomic; multi; locks; read_locks; per_element}: t) =
    dprintf "{var_opt=%a, offs_opt=%a; kind=%a; atomic=%B; multi=%B; locks=%a; read_locks=%a; per_element=%a}" (docOpt (CilType.Varinfo.pretty ())) var_opt (docOpt (CilType.Offset.pretty ())) offs_opt AccessKind.pretty kind atomic multi LockDomain.MustLockset.pretty locks LockDomain.MustLockset.pretty read_locks PerElementLocks.pretty per_element

  include Printable.SimplePretty (
    struct
      type nonrec t = t
      let pretty = pretty
    end
    )
end

module EventSet = SetDomain.ToppedSet (Event) (struct let topname = "All accesses" end)

(** Multi-threadedness flag domains. *)

module type S =
sig
  include Lattice.S
  val is_multi: t -> bool
  (** Has the program ever been multi-threaded? Also holds for {!get_recovered}. *)

  val is_currently_multi: t -> bool
  val is_main: t -> bool
  (** Is this the main thread in multi-threaded mode? *)

  val is_not_main: t -> bool
  val get_single: unit -> t
  val get_multi: unit -> t
  val get_main:  unit -> t
  val get_recovered: unit -> t
  (** Main thread, which has been multi-threaded, but is single-threaded again. *)
end

(* unused *)
module Trivial: S =
struct
  module TrivialNames =
  struct
    let name = "MT mode"
    let true_name = "Multithreaded"
    let false_name = "Singlethreaded"
  end
  include BoolDomain.MakeMayBool (TrivialNames)

  let is_multi x = x
  let is_currently_multi x = x
  let is_main _ = false
  let is_not_main x = x
  let get_single () = false
  let get_multi () = true
  let get_main  () = true
  let get_recovered () = true
end

(** Thread flag which distinguishes main thread as unique and whether it is single-threaded again. *)
module Simple: S =
struct
  module SimpleNames =
  struct
    let n () = 4
    let names = function
      | 0 -> "Singlethreaded"
      | 1 -> "Singlethreaded (recovered)"
      | 2 -> "Multithreaded (main)"
      | 3 -> "Multithreaded (other)"
      | _ -> "WHAT??"
  end
  include Lattice.Chain (SimpleNames)
  let is_multi x = x > 0
  let is_currently_multi x = x > 1
  let is_main x = x = 2
  let is_not_main x = x > 2
  let get_multi () = 3
  let get_main  () = 2
  let get_recovered () = 1
  let get_single () = 0
  let name () = "MT mode"
end

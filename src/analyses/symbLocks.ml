(** Symbolic lockset analysis for per-element (field or index) locking patterns ([symb_locks]).

    @see <https://doi.org/10.1145/2970276.2970337> Static race detection for device drivers: the Goblint approach. Section 5 and 6. *)

module LF = LibraryFunctions
module LP = SymbLocksDomain.LockingPattern
module Exp = SymbLocksDomain.Exp
module ILock = SymbLocksDomain.ILock
module VarEq = VarEq.Spec

module PS = SetDomain.ToppedSet (LP) (struct let topname = "All" end)

open GoblintCil
open Pretty
open Analyses

(* Note: This is currently more conservative than varEq --- but
   it should suffice for tests. *)
module Spec =
struct
  include Analyses.DefaultSpec

  (** The must-held locks, those of them that are held exclusively, i.e., not rwlocks held for reading, and the
      addresses that the function may have unlocked since its entry, also in its callees. *)
  module D =
  struct
    module L = SymbLocksDomain.Symbolic
    module U = Queries.AD
    include Lattice.Prod3 (L) (L) (U)
    let name () = "symbolic locks"
    let empty () = (L.top (), L.top (), U.empty ()) (* no locks held *)
    let add ask ~write e (all, exclusive, unlocked) = (L.add ask e all, (if write then L.add ask e exclusive else exclusive), unlocked)
    let remove (ask: Queries.ask) e (all, exclusive, unlocked) =
      (L.remove ask e all, L.remove ask e exclusive, U.join unlocked (ask.f (Queries.MayPointTo e)))
    let remove_var v (all, exclusive, unlocked) = (L.remove_var v all, L.remove_var v exclusive, unlocked)
    let filter f (all, exclusive, unlocked) = (L.filter f all, L.filter f exclusive, unlocked)
    let fold f (all, _, _) acc = L.fold f all acc
    let is_exclusive e (_, exclusive, _) = L.S.mem e exclusive
  end
  include Analyses.ValueContexts(D)

  let name () = "symb_locks"

  let startstate v = D.empty ()
  let threadenter man ~multiple lval f args = [D.empty ()]
  let threadspawn man ~multiple lval f args fman = man.local
  let exitstate  v = D.empty ()

  let branch man exp tv = man.local
  let body   man f = man.local

  let invalidate_exp ask exp st =
    D.filter (fun e -> not (VarEq.may_change ask exp e)) st

  let invalidate_lval ask lv st =
    invalidate_exp ask (mkAddrOf lv) st

  let assign man lval rval = invalidate_lval (Analyses.ask_of_man man) lval man.local

  let asm man outs ins clobbers =
    if asm_ignored () then
      DefaultSpec.asm man outs ins clobbers
    else (
      let ask = Analyses.ask_of_man man in
      let st = List.fold_left (fun st lval -> invalidate_lval ask lval st) man.local outs in
      if asm_clobbers_memory clobbers then
        let ptr_ins = List.filter (fun e -> Cil.isPointerType (Cilfacade.typeOf e)) ins in
        List.fold_left (fun st e -> invalidate_exp ask e st) st ptr_ins
      else
        st
    )

  let return man exp fundec =
    let rm list acc = List.fold_left (Fun.flip D.remove_var) acc list in
    rm fundec.slocals (rm fundec.sformals man.local)

  let enter man lval fexp f args =
    let (all, exclusive, _) = man.local in
    [(man.local, (all, exclusive, D.U.empty ()))]

  (** Whether the value of an expression depends only on locals whose address is not taken, which a callee cannot
      change: the address of a variable or of memory at such a pointer, with offsets of such indices. *)
  let rec is_stable = function
    | Const _ | SizeOf _ | SizeOfE _ | SizeOfStr _ | AlignOf _ | AlignOfE _ -> true
    | Lval (Var v, offset) -> not v.vglob && not v.vaddrof && is_stable_offset offset
    | Lval (Mem _, _) -> false
    | AddrOf lval | StartOf lval -> is_stable_address lval
    | UnOp (_, e, _) | CastE (_, _, e) -> is_stable e
    | BinOp (_, e1, e2, _) -> is_stable e1 && is_stable e2
    | Real _ | Imag _ | Question _ | AddrOfLabel _ -> false
  and is_stable_address = function
    | (Var _, offset) -> is_stable_offset offset
    | (Mem e, offset) -> is_stable e && is_stable_offset offset
  and is_stable_offset = function
    | NoOffset -> true
    | Field (_, offset) -> is_stable_offset offset
    | Index (e, offset) -> is_stable e && is_stable_offset offset

  (** After a call, the caller still holds a lock that the callee cannot have changed and may not have unlocked. In the
      callee, the lock's expression may use the caller's locals, which the callee's state does not have, so that any
      unlock there removes it. Whether the callee may have unlocked it is decided here, where the expression's value
      is known, from the addresses it may have unlocked. *)
  let combine_env man lval fexp f args fc au f_ask =
    let (all, exclusive, unlocked) = man.local in
    let (all', exclusive', unlocked') = au in
    let ask = Analyses.ask_of_man man in
    let kept lock =
      is_stable lock && (D.U.is_bot unlocked' || D.U.is_bot (D.U.meet unlocked' (ask.f (Queries.MayPointTo lock))))
    in
    let restore caller callee =
      if D.L.S.is_top caller || D.L.S.is_top callee then callee (* dead *)
      else D.L.S.union callee (D.L.S.filter kept caller)
    in
    (restore all all', restore exclusive exclusive', D.U.join unlocked unlocked')
  let combine_assign man lval fexp f args fc st2 f_ask = man.local

  let get_locks e st =
    let add_perel x xs =
      match LP.from_exps e x with
      | Some x -> PS.add x xs
      | None -> xs
    in
    D.fold add_perel st (PS.empty ())

  let get_all_locks (ask: Queries.ask) e st : PS.t =
    let exps =
      match ask.f (Queries.EqualSet e) with
      | a when not (Queries.ES.is_bot a) -> Queries.ES.add e a
      | _ -> Queries.ES.singleton e
    in
    if M.tracing then M.tracel "symb_locks" "get_all_locks exps %a = %a" d_plainexp e Queries.ES.pretty exps;
    if M.tracing then M.tracel "symb_locks" "get_all_locks st = %a" D.pretty st;
    let add_locks x xs = PS.union (get_locks x st) xs in
    let r = Queries.ES.fold add_locks exps (PS.empty ()) in
    if M.tracing then M.tracel "symb_locks" "get_all_locks %a = %a" d_plainexp e PS.pretty r;
    r

  let same_unknown_index (ask: Queries.ask) exp slocks =
    let uk_index_equal = Queries.must_be_equal ask in
    let lock_index ei ee x xs =
      match Exp.one_unknown_array_index x with
      | Some (true, i, e) when uk_index_equal ei i ->
        PS.add (zero, ee, e) xs
      | _ -> xs
    in
    match Exp.one_unknown_array_index exp with
    | Some (_, i, e) -> D.fold (lock_index i e) slocks (PS.empty ())
    | _ -> PS.empty ()

  let special man lval f arglist =
    let desc = LF.find f in
    match desc.special arglist, f.vname with
    | Lock { lock; try_ = false; write; _ }, _ -> (* a trylock may fail *)
      D.add (Analyses.ask_of_man man) ~write lock man.local
    | Unlock lock, _ ->
      D.remove (Analyses.ask_of_man man) lock man.local
    | _, _ ->
      let st =
        match lval with
        | Some lv -> invalidate_lval (Analyses.ask_of_man man) lv man.local
        | None -> man.local
      in
      let write_args =
        LibraryDesc.Accesses.find desc.accs ~kind:Write arglist
      in
      (* TODO: why doesn't invalidate_exp involve any reachable for deep write? *)
      List.fold_left (fun st e -> invalidate_exp (Analyses.ask_of_man man) e st) st write_args


  module A =
  struct
    module PLock =
    struct
      include CilType.Offset
      let name () = "p-lock"

      let pretty = d_offset (text "*")
      include Printable.SimplePretty (
        struct
          type nonrec t = t
          let pretty = pretty
        end
        )
    end
    module E = Printable.Either (PLock) (ILock)
    include SetDomain.Make (E)

    let name () = "symblock"
    let may_race lp lp2 = disjoint lp lp2
    let should_print lp = not (is_empty lp)
  end

  let add_per_element_access man e rw =
    (* Per-element returns a triple of exps, first are the "element" pointers,
       in the second and third positions are the respectively access and mutex.
       Access and mutex expressions have exactly the given "elements" as "prefixes".

       To know if a access-mutex pair matches our per-element pattern we listify
       the offset (adding dereferencing to our special offset type). Then we take
       the longest common prefix till a dereference and check if the rest is "concrete".
    *)
    let one_perelem (e,a,l) xs =
      (* ignore (printf "one_perelem (%a,%a,%a)\n" Exp.pretty e Exp.pretty a Exp.pretty l); *)
      if M.tracing then M.tracel "symb_locks" "one_perelem (%a,%a,%a)" Exp.pretty e Exp.pretty a Exp.pretty l;
      match Exp.fold_offs (Exp.replace_base (dummyFunDec.svar,`NoOffset) e l) with
      | Some (v, o) ->
        (* ignore (printf "adding lock %s\n" l); *)
        A.add (`Left o) xs
      | None -> xs
    in
    (* Array lockstep also returns a triple of exps. Second and third elements in
       triples are access and mutex exps. Common index is replaced with *.
       First element is unused.

       To find if this pattern matches, we try to separate the base variable and
       the index from both -- access exp and mutex exp. We check if indexes match
       and the rest is concrete. Then replace the common index with *. *)
    let one_lockstep (_,a,m) xs =
      match m with
      | AddrOf (Var v,o) ->
        let lock = ILock.of_mval (v, o) in
        A.add (`Right lock) xs
      | _ ->
        Messages.info ~category:Unsound "Internal error: found a strange lockstep pattern.";
        xs
    in
    let do_perel e xs =
      match get_all_locks (Analyses.ask_of_man man) e man.local with
      | a
        when not (PS.is_top a || PS.is_empty a)
        -> PS.fold one_perelem a xs
      | _ -> xs
    in
    let do_lockstep e xs =
      match same_unknown_index (Analyses.ask_of_man man) e man.local with
      | a
        when not (PS.is_top a || PS.is_empty a)
        -> PS.fold one_lockstep a xs
      | _ -> xs
    in
    let matching_exps =
      Queries.ES.meet
        (match man.ask (Queries.EqualSet e) with
         | es when not (Queries.ES.is_top es || Queries.ES.is_empty es)
           -> Queries.ES.add e es
         | _ -> Queries.ES.singleton e)
        (match man.ask (Queries.Regions e) with
         | ls when not (Queries.LS.is_top ls || Queries.LS.is_empty ls)
           -> let add_exp x xs =
                try Queries.ES.add (Mval.Exp.to_cil_exp x) xs
                with Lattice.BotValue -> xs
           in begin
             try Queries.LS.fold add_exp ls (Queries.ES.singleton e)
             with Lattice.TopValue -> Queries.ES.top () end
         | _ -> Queries.ES.singleton e)
    in
    Queries.ES.fold do_lockstep matching_exps
      (Queries.ES.fold do_perel matching_exps (A.empty ()))

  (** The per-element locks held at an access to the pointee of an address: the offsets of the accessed part and of
      the lock relative to their common element, for the address and the expressions that must be equal to it. Both
      offsets consist of fields, and the accessed part's also of indices, so that the lock is in the same element,
      e.g., the same instance of a struct. Each pair records whether the lock is held exclusively. *)
  let per_element_locks (ask: Queries.ask) e st =
    let exps =
      match ask.f (Queries.EqualSet e) with
      | a when not (Queries.ES.is_bot a) -> Queries.ES.add e a
      | _ -> Queries.ES.singleton e
    in
    (* The path of an address, i.e., with a final [EAddr]: a pointer [p] is the address [&*p]. *)
    let address e =
      match List.rev (LP.toEl e) with
      | [] -> []
      | LP.EAddr :: _ as path -> List.rev path
      | path -> List.rev (LP.EAddr :: LP.EDeref :: path)
    in
    let rec common a l =
      match a, l with
      | x :: a, y :: l when LP.ee_equal x y -> common a l
      | _ -> (a, l)
    in
    let rec offset ~indices = function
      | [LP.EAddr] -> Some NoOffset
      | LP.EField f :: path -> Option.map (fun o -> Field (f, o)) (offset ~indices path)
      | LP.EIndex i :: path when indices -> Option.map (fun o -> Index (i, o)) (offset ~indices path)
      | _ -> None
    in
    let add exp lock acc =
      match address exp, address lock with
      | (x :: _ as a), (y :: _ as l) when LP.ee_equal x y ->
        let exclusive = D.is_exclusive lock st in
        let (a, l) = common a l in
        begin match offset ~indices:true a, offset ~indices:false l with
          | Some access, Some lock -> AccessDomain.PerElementLocks.add (access, lock, exclusive) acc
          | _ -> acc
        end
      | _ -> acc
    in
    if D.is_bot st then AccessDomain.PerElementLocks.bot ()
    else D.fold (fun lock acc -> Queries.ES.fold (fun exp acc -> add exp lock acc) exps acc) st (AccessDomain.PerElementLocks.empty ())

  let query man (type a) (q: a Queries.t): a Queries.result =
    match q with
    | Queries.PerElementLocks e -> per_element_locks (Analyses.ask_of_man man) e man.local
    | _ -> Queries.Result.top q

  let access man (a: Queries.access) =
    match a with
    | Point ->
      A.empty ()
    | Memory {exp = e; _} ->
      add_per_element_access man e false
end

let _ =
  MCP.register_analysis (module Spec : MCPSpec)

(** Analysis of disjoint heap regions for dynamically allocated memory ([region]).

    @see <https://doi.org/10.1007/978-3-642-03237-0_13> Seidl, H., Vojdani, V. Region Analysis for Race Detection. *)

open Batteries
open GoblintCil
open Analyses

module RegMap = RegionDomain.RegMap
module RegPart = RegionDomain.RegPart
module Reg = RegionDomain.Reg

module Spec =
struct
  include Analyses.DefaultSpec

  module D = RegMap
  module G = RegPart
  include Analyses.ValueContexts(D)

  module V =
  struct
    include Printable.UnitConf (struct let name = "partitions" end)
    include StdV
  end

  let regions exp part reg : Mval.Exp.t list =
    let ev = Reg.eval_exp exp in
    Reg.related_globals ev (part,reg)

  let is_bullet exp part reg : bool =
    match Reg.eval_exp exp with
    | Some (_,v,_) -> (try RegionDomain.RS.is_single_bullet (RegMap.find v reg) with Not_found -> false)
    | _ -> false

  let get_region man e =
    let regpart = man.global () in
    if is_bullet e regpart man.local then
      None
    else
      Some (regions e regpart man.local)

  (* queries *)
  let query man (type a) (q: a Queries.t): a Queries.result =
    match q with
    | Queries.Regions e ->
      let regpart = man.global () in
      if is_bullet e regpart man.local then Queries.Result.bot q (* TODO: remove bot *) else
        let ls = List.fold_left (Fun.flip Queries.LS.add) (Queries.LS.empty ()) (regions e regpart man.local) in
        ls
    | _ -> Queries.Result.top q

  module Lvals = SetDomain.Make (Mval.Exp)
  module A =
  struct
    include Printable.Option (Lvals) (struct let name = "no region" end)
    let name () = "region"
    let may_race r1 r2 = match r1, r2 with
      | None, _
      | _, None -> false
      (* TODO: Should it happen in the first place that RegMap has empty value? Happens in 09-regions/34-escape_rc *)
      | Some r1, _ when Lvals.is_empty r1 -> true
      | _, Some r2 when Lvals.is_empty r2 -> true
      | Some r1, Some r2 when Lvals.disjoint r1 r2 -> false
      | _, _ -> true
    let should_print r = match r with
      | Some r when Lvals.is_empty r -> false
      | _ -> true
  end
  let access man (a: Queries.access) =
    match a with
    | Point ->
      Some (Lvals.empty ())
    | Memory {exp = e; _} ->
      (* TODO: remove regions that cannot be reached from the var*)
      (* forget specific indices *)
      (* TODO: If indices are topped, could they not be collected in the first place? *)
      Option.map (Lvals.of_list % List.map (Tuple2.map2 Offset.Exp.top_indices)) (get_region man e)

  (* transfer functions *)
  let assign man (lval:lval) (rval:exp) : D.t =
    let reg = man.local in
    let old_regpart = man.global () in
    let regpart, reg = Reg.assign lval rval (old_regpart, reg) in
    man.sideg () regpart;
    reg

  let branch man (exp:exp) (tv:bool) : D.t =
    man.local

  let body man (f:fundec) : D.t =
    man.local

  let return man (exp:exp option) (f:fundec) : D.t =
    let locals = f.sformals @ f.slocals in
    let reg = man.local in
    let old_regpart = man.global () in
    let regpart, reg = match exp with
      | Some exp ->
        Reg.assign (ReturnUtil.return_lval ()) exp (old_regpart, reg)
      | None -> (old_regpart, reg)
    in
    let regpart, reg = Reg.kill_vars locals (Reg.remove_vars locals (regpart, reg)) in
    man.sideg () regpart;
    reg


  let enter man (lval: lval option) fexp (fundec:fundec) (args:exp list) : (D.t * D.t) list =
    let rec fold_right2 f xs ys r =
      match xs, ys with
      | x::xs, y::ys -> f x y (fold_right2 f xs ys r)
      | _ -> r
    in
    let reg = man.local in
    let f x r reg = Reg.assign (var x) r reg in
    let old_regpart = man.global () in
    let regpart, reg = fold_right2 f fundec.sformals args (old_regpart,reg) in
    man.sideg () regpart;
    [man.local, reg]

  let combine_env man lval fexp f args fc au f_ask =
    man.local

  let combine_assign man (lval:lval option) fexp (f:fundec) (args:exp list) fc (au:D.t) (f_ask: Queries.ask) : D.t =
    let reg = au in
    let old_regpart = man.global () in
    let regpart, reg = match lval with
      | None -> (old_regpart, reg)
      | Some lval -> Reg.assign lval (AddrOf (ReturnUtil.return_lval ())) (old_regpart, reg)
    in
    let regpart, reg = Reg.remove_vars [ReturnUtil.return_varinfo ()] (regpart, reg) in
    man.sideg () regpart;
    reg

  let asm man outs ins clobbers =
    if asm_ignored () then
      DefaultSpec.asm man outs ins clobbers
    else (
      (* A local variable that is an output gets an unknown value, so its region becomes unknown.
         Writes to other outputs and through the "memory" clobber are handled like writes by unknown functions, i.e., ignored. *)
      let forget (lval: lval) st =
        match Reg.eval_exp (Lval lval) with
        | Some (false, ((x, _) as vf), _) when not x.vglob ->
          let (p, m) = Reg.kill x st in
          (p, RegMap.remove vf m)
        | _ -> st
      in
      snd (List.fold_right forget outs (man.global (), man.local))
    )

  let special man (lval: lval option) (f:varinfo) (arglist:exp list) : D.t =
    let desc = LibraryFunctions.find f in
    match desc.special arglist with
    | Malloc _ | Calloc _ | Realloc _ | Alloca _ -> begin
        match lval with
        | Some lv ->
          let reg = man.local in
          let old_regpart = man.global () in
          (* TODO: should realloc use arg region if failed/in-place? *)
          let regpart, reg = Reg.assign_bullet lv (old_regpart, reg) in
          man.sideg () regpart;
          reg
        | _ -> man.local
      end
    | _ ->
      man.local

  let startstate v =
    RegMap.bot ()

  let threadenter man ~multiple lval f args =
    [RegMap.bot ()]
  let threadspawn man ~multiple lval f args fman =
    let reg = man.local in
    let old_regpart = man.global () in
    let regpart, reg = List.fold_right Reg.assign_escape args (old_regpart, reg) in
    man.sideg () regpart;
    reg

  let exitstate v = RegMap.bot ()

  let name () = "region"
end

let _ =
  MCP.register_analysis (module Spec : MCPSpec)

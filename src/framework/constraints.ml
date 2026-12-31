(** Construction of a {{!Goblint_constraint} constraint system} from an {{!Analyses.Spec} analysis specification} and {{!MyCFG.CfgBackward} CFGs}.
    Transformatons of analysis specifications as functors. *)

open Batteries
open GoblintCil
open MyCFG
open Analyses
open Goblint_constraint.ConstrSys
open GobConfig


type Goblint_backtrace.mark += TfLocation of location

let () = Goblint_backtrace.register_mark_printer (function
    | TfLocation loc ->
      Some ("transfer function at " ^ CilType.Location.show loc)
    | _ -> None (* for other marks *)
  )


module type Increment =
sig
  val increment: increment_data option
end


(** The main point of this file---generating a [DemandGlobConstrSys] from a [Spec]. *)
module FromSpec (S:Spec) (Cfg:CfgBackward) (I: Increment)
  : sig
    include DemandGlobConstrSys with module LVar = VarF (S.C)
                                 and module GVar = GVarF (S.V)
                                 and module D = S.D
                                 and module G = GVarG (S.G) (S.C)
  end
=
struct
  type lv = MyCFG.node * S.C.t
  (* type gv = varinfo *)
  type ld = S.D.t
  (* type gd = S.G.t *)
  module LVar = VarF (S.C)
  module GVar = GVarF (S.V)
  module D = S.D
  module G = GVarG (S.G) (S.C)

  (* Two global invariants:
     1. S.V -> S.G  --  used for Spec
     2. fundec -> set of S.C  --  used for IterSysVars Node *)

  let sync man =
    match man.prev_node, Cfg.prev man.prev_node with
    | _, _ :: _ :: _ -> (* Join in CFG. *)
      S.sync man `Join
    | FunctionEntry f, _ -> (* Function entry, also needs sync because partial contexts joined by solver, see 00-sanity/35-join-contexts. *)
      S.sync man (`JoinCall f)
    | _, _ -> S.sync man `Normal

  let side_context sideg f c =
    if !AnalysisState.postsolving then
      sideg (GVar.contexts f) (G.create_contexts (G.CSet.singleton c))

  let common_man var edge prev_node pval (getl:lv -> ld) sidel demandl getg sideg : (D.t, S.G.t, S.C.t, S.V.t) man * D.t list ref * (lval option * lval option * varinfo * exp list * D.t * bool) list ref =
    let r = ref [] in
    let spawns = ref [] in
    (* now watch this ... *)
    let rec man =
      { ask     = (fun (type a) (q: a Queries.t) -> S.query man q)
      ; emit    = (fun _ -> failwith "emit outside MCP")
      ; node    = fst var
      ; prev_node = prev_node
      ; control_context = snd var |> Obj.obj
      ; context = snd var |> Obj.obj
      ; edge    = edge
      ; local   = pval
      ; global  = (fun g -> G.spec (getg (GVar.spec g)))
      ; spawn   = spawn
      ; split   = (fun (d:D.t) es -> assert (List.is_empty es); r := d::!r)
      ; sideg   = (fun g d -> sideg (GVar.spec g) (G.create_spec d))
      }
    and spawn ?(multiple=false) ~result_lval lval f args =
      (* TODO: adjust man node/edge? *)
      (* TODO: don't repeat for all paths that spawn same *)
      let ds = S.threadenter ~multiple man lval f args in
      List.iter (fun d ->
          match Cilfacade.find_varinfo_fundec f with
          | fd ->
            spawns := (result_lval, lval, f, args, d, multiple) :: !spawns;
            let c = S.context man fd d in
            sidel (FunctionEntry fd, c) d;
            demandl (Function fd, c)
          | exception Not_found ->
            (* [d] is the combined child state returned by MCP threadenter,
               so queries use the created thread's ID. *)
            let rec special_man =
              { man with
                ask = (fun (type a) (q: a Queries.t) -> S.query special_man q);
                local = d;
                prev_node = Function dummyFunDec;
              }
            in
            let d = S.special special_man None f args in
            M.error ~category:Imprecise ~tags:[Category Unsound] "Created a thread from unknown function %s" f.vname;
            (* must still sync for side effects, e.g., old sync-based none privatization soundness in 02-base/51-spawn-special *)
            let rec sync_man =
              { special_man with
                ask = (fun (type a) (q: a Queries.t) -> S.query sync_man q);
                local = d;
              }
            in
            let d = sync sync_man in
            spawns := (result_lval, lval, f, args, d, multiple) :: !spawns
        ) ds
    in
    (* ... nice, right! *)
    let pval = sync man in
    { man with local = pval }, r, spawns

  let rec bigsqcup = function
    | []    -> D.bot ()
    | [x]   -> x
    | x::xs -> D.join x (bigsqcup xs)

  let thread_spawns man d spawns =
    if List.is_empty spawns then
      d
    else
      let rec man' =
        { man with
          ask = (fun (type a) (q: a Queries.t) -> S.query man' q)
        ; local = d
        }
      in
      (* TODO: don't forget path dependencies *)
      let one_spawn (result_lval, lval, f, args, fd, multiple) =
        let rec fman =
          { man with
            ask = (fun (type a) (q: a Queries.t) -> S.query fman q)
          ; local = fd
          }
        in
        let d = S.threadspawn man' ~multiple lval f args fman in
        Option.map_default (fun lval ->
            (* [threadspawn] has processed [EnterMultiThreaded], so this is an
               ordinary creator assignment in multithreaded mode. *)
            let rec assign_man =
              { man' with
                ask = (fun (type a) (q: a Queries.t) -> S.query assign_man q);
                local = d;
              }
            in
            (* Unless thread creations may fail, they return zero. Other calls that spawn threads, e.g., undefined
               functions that get function pointers, return unknown values. *)
            let is_thread_create = match man.edge with
              | Proc (_, Lval (Var f, NoOffset), args) ->
                begin match (LibraryFunctions.find ~nowarn:true f).special args with
                  | ThreadCreate _ -> true
                  | _ -> false
                end
              | _ -> false
            in
            let result = match Cil.unrollType (Cilfacade.typeOfLval lval) with
              | TInt (ik, _) when is_thread_create && not (get_bool "sem.thread.fail") -> Cil.kinteger ik 0
              | _ -> MyCFG.unknown_exp
            in
            S.assign assign_man lval result
          ) d result_lval
      in
      bigsqcup (List.map one_spawn spawns)

  let common_join man d splits spawns =
    thread_spawns man (bigsqcup (d :: splits)) spawns

  let common_joins man ds splits spawns = common_join man (bigsqcup ds) splits spawns

  let tf_assign var edge prev_node lv e getl sidel demandl getg sideg d =
    let man, r, spawns = common_man var edge prev_node d getl sidel demandl getg sideg in
    let d = S.assign man lv e in (* Force transfer function to be evaluated before dereferencing in common_join argument. *)
    common_join man d !r !spawns

  let tf_vdecl var edge prev_node v getl sidel demandl getg sideg d =
    let man, r, spawns = common_man var edge prev_node d getl sidel demandl getg sideg in
    let d = S.vdecl man v in (* Force transfer function to be evaluated before dereferencing in common_join argument. *)
    common_join man d !r !spawns

  let normal_return r fd man sideg =
    let spawning_return = S.return man r fd in
    let nval = S.sync { man with local = spawning_return } `Return in
    nval

  let toplevel_kernel_return r fd man sideg =
    let st = if fd.svar.vname = MyCFG.dummy_func.svar.vname then man.local else S.return man r fd in
    let spawning_return = S.return {man with local = st} None MyCFG.dummy_func in
    let nval = S.sync { man with local = spawning_return } `Return in
    nval

  let tf_ret var edge prev_node ret fd getl sidel demandl getg sideg d =
    let man, r, spawns = common_man var edge prev_node d getl sidel demandl getg sideg in
    let d = (* Force transfer function to be evaluated before dereferencing in common_join argument. *)
      if (CilType.Fundec.equal fd MyCFG.dummy_func ||
          List.mem fd.svar.vname (get_string_list "mainfun")) &&
         get_bool "kernel"
      then toplevel_kernel_return ret fd man sideg
      else normal_return ret fd man sideg
    in
    common_join man d !r !spawns

  let tf_entry var edge prev_node fd getl sidel demandl getg sideg d =
    (* Side effect function context here instead of at sidel to FunctionEntry,
       because otherwise context for main functions (entrystates) will be missing or pruned during postsolving. *)
    let c: unit -> S.C.t = snd var |> Obj.obj in
    side_context sideg fd (c ());
    let man, r, spawns = common_man var edge prev_node d getl sidel demandl getg sideg in
    let d = S.body man fd in (* Force transfer function to be evaluated before dereferencing in common_join argument. *)
    common_join man d !r !spawns

  let tf_test var edge prev_node e tv getl sidel demandl getg sideg d =
    let man, r, spawns = common_man var edge prev_node d getl sidel demandl getg sideg in
    let d = S.branch man e tv in (* Force transfer function to be evaluated before dereferencing in common_join argument. *)
    common_join man d !r !spawns

  let tf_normal_call man lv e (f:fundec) args getl sidel demandl getg sideg =
    let combine (cd, fc, fd) =
      if M.tracing then M.traceli "combine" "local: %a" S.D.pretty cd;
      if M.tracing then M.trace "combine" "function: %a" S.D.pretty fd;
      let rec cd_man =
        { man with
          ask = (fun (type a) (q: a Queries.t) -> S.query cd_man q);
          local = cd;
        }
      in
      let fd_man =
        (* Inner scope to prevent unsynced fd_man from being used. *)
        (* Extra sync in case function has multiple returns.
           Each `Return sync is done before joining, so joined value may be unsound.
           Since sync is normally done before tf (in common_man), simulate it here for fd. *)
        (* TODO: don't do this extra sync here *)
        let rec sync_man =
          { man with
            ask = (fun (type a) (q: a Queries.t) -> S.query sync_man q);
            local = fd;
            prev_node = Function f;
          }
        in
        (* TODO: more accurate man? *)
        let synced = sync sync_man in
        let rec fd_man =
          { sync_man with
            ask = (fun (type a) (q: a Queries.t) -> S.query fd_man q);
            local = synced;
          }
        in
        fd_man
      in
      let r = List.fold_left (fun acc fd1 ->
          let rec fd1_man =
            { fd_man with
              ask = (fun (type a) (q: a Queries.t) -> S.query fd1_man q);
              local = fd1;
            }
          in
          let combine_enved = S.combine_env cd_man lv e f args fc fd1_man.local (Analyses.ask_of_man fd1_man) in
          let rec combine_assign_man =
            { cd_man with
              ask = (fun (type a) (q: a Queries.t) -> S.query combine_assign_man q);
              local = combine_enved;
            }
          in
          S.D.join acc (S.combine_assign combine_assign_man lv e f args fc fd1_man.local (Analyses.ask_of_man fd1_man))
        ) (S.D.bot ()) (S.paths_as_set fd_man)
      in
      if M.tracing then M.traceu "combine" "combined local: %a" S.D.pretty r;
      r
    in
    let paths = S.enter man lv e f args in
    let paths = List.map (fun (c,v) -> (c, S.context man f v, v)) paths in
    List.iter (fun (c,fc,v) -> if not (S.D.is_bot v) then sidel (FunctionEntry f, fc) v) paths;
    let paths = List.map (fun (c,fc,v) -> (c, fc, if S.D.is_bot v then v else getl (Function f, fc))) paths in
    (* Don't filter bot paths, otherwise LongjmpLifter is not called. *)
    (* let paths = List.filter (fun (c,fc,v) -> not (D.is_bot v)) paths in *)
    let paths = List.map (Tuple3.map2 Option.some) paths in
    if M.tracing then M.traceli "combine" "combining";
    let paths = List.map combine paths in
    let r = List.fold_left D.join (D.bot ()) paths in
    if M.tracing then M.traceu "combine" "combined: %a" S.D.pretty r;
    r


  let rec tf_proc var edge prev_node lv e args getl sidel demandl getg sideg d =
    let tf_special_call man f =
      let once once_control init_routine =
        (* Executes leave event for new local state d if it is not bottom *)
        let leave_once d =
          if not (S.D.is_bot d) then
            let rec man' =
              { man with
                ask = (fun (type a) (q: a Queries.t) -> S.query man' q);
                local = d;
              }
            in
            S.event man' (Events.LeaveOnce { once_control }) man'
          else
            S.D.bot ()
        in
        let first_call =
          let d' = S.event man (Events.EnterOnce { once_control;  ran = false }) man in
          tf_proc var edge prev_node None init_routine [] getl sidel demandl getg sideg d'
        in
        let later_call = S.event man (Events.EnterOnce { once_control;  ran = true }) man in
        D.join (leave_once first_call) (leave_once later_call)
      in
      let is_once = LibraryFunctions.find ~nowarn:true f in
      (* If the prototpye for a library function is wrong, this will throw an exception. Such exceptions are usually unrelated to pthread_once, it is just that the call to `is_once.special` raises here *)
      match is_once.special args with
      | Once { once_control; init_routine } -> once once_control init_routine
      | _  -> S.special man lv f args
    in
    let man, r, spawns = common_man var edge prev_node d getl sidel demandl getg sideg in
    let functions, unknown =
      match e with
      | Lval (Var v, NoOffset) ->
        (* Handle statically known function call directly.
           Allows deactivating base. *)
        [v], false
      | _ ->
        (* Depends on base for query. *)
        let ad = man.ask (Queries.EvalFunvar e) in
        let functions = Queries.AD.to_var_may ad in
        if not (Queries.AD.may_be_unknown ad) then
          functions, false
        else if get_bool "sem.unknown_function.address-taken" then (
          (* The unknown function is an undefined one, called below, or a defined one whose address is taken and that
             may be called through e. *)
          let ftyp = Cilfacade.typeOf e in
          let address_taken = List.filter_map (fun fd ->
              if Cilfacade.callable_through ftyp args fd then Some fd.svar else None
            ) (ResettableLazy.force Cilfacade.address_taken_fundecs)
          in
          List.sort_uniq CilType.Varinfo.compare (functions @ address_taken), true
        )
        else (
          (* An unknown function is not called. *)
          if !AnalysisState.postsolving then AnalysisState.call_ignored := true;
          functions, false
        )
    in
    let one_function f =
      match Cil.unrollType f.vtype with
      | TFun (_, params, var_arg, attrs)  ->
        if Cil.hasAttribute "missingproto" attrs then (
          M.msg_final Warning ~category:Program "Function declaration missing";
          M.warn ~category:Program "Function declaration missing for %s" f.vname
        );
        let arg_length = List.length args in
        let p_length = Option.map_default List.length 0 params in
        (* Check whether number of arguments fits. *)
        (* If params is None, the function or its parameters are not declared, so we still analyze the unknown function call. *)
        if Option.is_none params || p_length = arg_length || (var_arg && arg_length >= p_length) then
          let d =
            (match Cilfacade.find_varinfo_fundec f with
             | fd when LibraryFunctions.use_special f.vname ->
               M.info ~category:Analyzer "Using special for defined function %s" f.vname;
               tf_special_call man f
             | fd ->
               tf_normal_call man lv e fd args getl sidel demandl getg sideg
             | exception Not_found ->
               tf_special_call man f)
          in
          Some d
        else begin
          let geq = if var_arg then ">=" else "" in
          match Cilfacade.find_varinfo_fundec f with
          | fd when not (LibraryFunctions.use_special f.vname) ->
            (* As in the calling convention, a defined function takes the arguments it declares, and the values of
               missing ones are unknown. The analyses bind parameters to the arguments up to the shorter list. *)
            M.warn ~category:Call ~tags:[CWE 685] "Potential call to function %a with wrong number of arguments (expected: %s%d, actual: %d). Extra arguments are ignored, missing ones are unknown." CilType.Varinfo.pretty f geq p_length arg_length;
            let args = args @ List.init (max 0 (p_length - arg_length)) (fun _ -> MyCFG.unknown_exp) in
            Some (tf_normal_call man lv e fd args getl sidel demandl getg sideg)
          | _
          | exception Not_found ->
            (* A library function's specification would not match the arguments. *)
            M.warn ~category:Unsound ~tags:[Category Call; CWE 685] "Potential call to function %a with wrong number of arguments (expected: %s%d, actual: %d). This call will be ignored." CilType.Varinfo.pretty f geq p_length arg_length;
            if !AnalysisState.postsolving then AnalysisState.call_ignored := true;
            None
        end
      | _ ->
        M.warn ~category:Call "Something that is not a function (%a) is called." CilType.Varinfo.pretty f;
        None
    in
    let funs = List.filter_map one_function functions in
    let funs =
      if unknown then
        (* As any undefined function, it may access what the arguments point to and call the functions there. *)
        tf_special_call man Cil.dummyFunDec.svar :: funs
      else
        funs
    in
    if [] = funs && not (S.D.is_bot man.local) then begin
      M.msg_final Warning ~category:Unsound ~tags:[Category Call] "No suitable function to call";
      M.warn ~category:Unsound ~tags:[Category Call] "No suitable function to be called at call site. Continuing with state before call.";
      d (* because LevelSliceLifter *)
    end else
      common_joins man funs !r !spawns

  let tf_asm var edge prev_node outs ins clobbers getl sidel demandl getg sideg d =
    let man, r, spawns = common_man var edge prev_node d getl sidel demandl getg sideg in
    (* Read-write outputs (constraint "+...") are also inputs. *)
    let read_outs = List.filter_map (fun (_, constr, lval) -> if String.contains constr '+' then Some (Lval lval) else None) outs in
    let outs = List.map Tuple3.third outs in
    let ins = read_outs @ List.map Tuple3.third ins in
    let d = S.asm man outs ins clobbers in (* Force transfer function to be evaluated before dereferencing in common_join argument. *)
    common_join man d !r !spawns

  let tf_skip var edge prev_node getl sidel demandl getg sideg d =
    let man, r, spawns = common_man var edge prev_node d getl sidel demandl getg sideg in
    let d = S.skip man in (* Force transfer function to be evaluated before dereferencing in common_join argument. *)
    common_join man d !r !spawns

  let tf var getl sidel demandl getg sideg prev_node edge d =
    begin match edge with
      | Assign (lv,rv) -> tf_assign var edge prev_node lv rv
      | VDecl (v)      -> tf_vdecl var edge prev_node v
      | Proc (r,f,ars) -> tf_proc var edge prev_node r f ars
      | Entry f        -> tf_entry var edge prev_node f
      | Ret (r,fd)     -> tf_ret var edge prev_node r fd
      | Test (p,b)     -> tf_test var edge prev_node p b
      | ASM (_, outs, ins, clobbers) -> tf_asm var edge prev_node outs ins clobbers
      | Skip           -> tf_skip var edge prev_node
    end getl sidel demandl getg sideg d

  let tf var getl sidel demandl getg sideg prev_node (_,edge) d (f,t) =
    let old_loc  = !Goblint_tracing.current_loc in
    let old_loc2 = !Goblint_tracing.next_loc in
    Goblint_tracing.current_loc := f;
    Goblint_tracing.next_loc := t;
    Goblint_backtrace.protect ~mark:(fun () -> TfLocation f) ~finally:(fun () ->
        Goblint_tracing.current_loc := old_loc;
        Goblint_tracing.next_loc := old_loc2
      ) (fun () ->
        let d       = tf var getl sidel demandl getg sideg prev_node edge d in
        d
      )

  let tf (v,c) (edges, u) getl sidel demandl getg sideg =
    let pval = getl (u,c) in
    let _, locs = List.fold_right (fun (f,e) (t,xs) -> f, (f,t)::xs) edges (Node.location v,[]) in
    List.fold_left2 (|>) pval (List.map (tf (v,Obj.repr (fun () -> c)) getl sidel demandl getg sideg u) edges) locs

  let tf (v,c) (e,u) getl sidel demandl getg sideg =
    let old_node = !current_node in
    let old_fd = Option.map Node.find_fundec old_node |? Cil.dummyFunDec in
    let new_fd = Node.find_fundec v in
    if not (CilType.Fundec.equal old_fd new_fd) then
      Timing.Program.enter new_fd.svar.vname;
    let old_context = !M.current_context in
    current_node := Some u;
    M.current_context := Some (Obj.magic c); (* magic is fine because Spec is top-level Control Spec *)
    Fun.protect ~finally:(fun () ->
        current_node := old_node;
        M.current_context := old_context;
        if not (CilType.Fundec.equal old_fd new_fd) then
          Timing.Program.exit new_fd.svar.vname
      ) (fun () ->
        let d       = tf (v,c) (e,u) getl sidel demandl getg sideg in
        d
      )

  let system (v,c) =
    match v with
    | FunctionEntry _ ->
      None
    | _ ->
      let tf getl sidel demandl getg sideg =
        let tf' eu = tf (v,c) eu getl sidel demandl getg sideg in

        match NodeH.find_option CfgTools.node_scc_global v with
        | Some scc when NodeH.mem scc.prev v && NodeH.length scc.prev = 1 ->
          (* Limited to loops with only one entry node. Otherwise unsound as is. *)
          (* TODO: Is it possible to do soundly for multi-entry loops? *)
          let stricts = NodeH.find_default scc.prev v [] in
          let xs_stricts = List.map tf' stricts in
          (* Evaluate non-strict for dead code warnings. See 00-sanity/36-strict-loop-dead. *)
          let equal = [%eq: (CilType.Location.t * Edge.t) list * Node.t] in
          let is_strict eu = List.exists (equal eu) stricts in
          let non_stricts = List.filter (neg is_strict) (Cfg.prev v) in
          let xs_non_stricts = List.map tf' non_stricts in
          if List.for_all S.D.is_bot xs_stricts then
            S.D.bot ()
          else (
            let xs_strict = List.fold_left S.D.join (S.D.bot ()) xs_stricts in
            List.fold_left S.D.join xs_strict xs_non_stricts
          )
        | _ ->
          let xs = List.map tf' (Cfg.prev v) in
          List.fold_left S.D.join (S.D.bot ()) xs
      in
      Some tf

  let iter_vars getl getg vq fl fg =
    (* vars for Spec *)
    let rec man =
      { ask    = (fun (type a) (q: a Queries.t) -> S.query man q)
      ; emit   = (fun _ -> failwith "Cannot \"emit\" in query context.")
      ; node   = MyCFG.dummy_node (* TODO maybe ask should take a node (which could be used here) instead of a location *)
      ; prev_node = MyCFG.dummy_node
      ; control_context = (fun () -> man_failwith "No context in query context.")
      ; context = (fun () -> man_failwith "No context in query context.")
      ; edge    = MyCFG.Skip
      ; local  = S.startstate Cil.dummyFunDec.svar (* bot and top both silently raise and catch Deadcode in DeadcodeLifter *)
      ; global = (fun g -> G.spec (getg (GVar.spec g)))
      ; spawn  = (fun ?(multiple=false) ~result_lval v d    -> failwith "Cannot \"spawn\" in query context.")
      ; split  = (fun d es   -> failwith "Cannot \"split\" in query context.")
      ; sideg  = (fun v g    -> failwith "Cannot \"split\" in query context.")
      }
    in
    let f v = fg (GVar.spec (Obj.obj v)) in
    S.query man (IterSysVars (vq, f));

    (* node vars for locals *)
    match vq with
    | Node {node; fundec} ->
      let fd = Option.default_delayed (fun () -> Node.find_fundec node) fundec in
      let cs = G.contexts (getg (GVar.contexts fd)) in
      G.CSet.iter (fun c ->
          fl (node, c)
        ) cs
    | _ ->
      ()

  let sys_change getl getg =
    let open CompareCIL in

    let c = match I.increment with
      | Some {changes; _} -> changes
      | None -> empty_change_info ()
    in
    List.(Logs.info "change_info = { unchanged = %d; changed = %d (with unchangedHeader = %d); added = %d; removed = %d }" (length c.unchanged) (length c.changed) (BatList.count_matching (fun c -> c.unchangedHeader) c.changed) (length c.added) (length c.removed));

    let changed_funs = List.filter_map (function
        | {old = {def = Some (Fun f); _}; diff = None; _} ->
          Logs.info "Completely changed function: %s" f.svar.vname;
          Some f
        | _ -> None
      ) c.changed
    in
    let part_changed_funs = List.filter_map (function
        | {old = {def = Some (Fun f); _}; diff = Some nd; _} ->
          Logs.info "Partially changed function: %s" f.svar.vname;
          Some (f, nd.primObsoleteNodes, nd.unchangedNodes)
        | _ -> None
      ) c.changed
    in
    let removed_funs = List.filter_map (function
        | {def = Some (Fun f); _} ->
          Logs.info "Removed function: %s" f.svar.vname;
          Some f
        | _ -> None
      ) c.removed
    in

    let module HM = Hashtbl.Make (Var2 (LVar) (GVar)) in

    let mark_node hm f node =
      iter_vars getl getg (Node {node; fundec = Some f}) (fun v ->
          HM.replace hm (`L v) ()
        ) (fun v ->
          HM.replace hm (`G v) ()
        )
    in

    let reluctant = GobConfig.get_bool "incremental.reluctant.enabled" in
    let reanalyze_entry f =
      (* destabilize the entry points of a changed function when reluctant is off,
         or the function is to be force-reanalyzed  *)
      (not reluctant) || CompareCIL.VarinfoSet.mem f.svar c.exclude_from_rel_destab
    in
    let obsolete_ret = HM.create 103 in
    let obsolete_entry = HM.create 103 in
    let obsolete_prim = HM.create 103 in

    (* When reluctant is on:
       Only add function entry nodes to obsolete_entry if they are in force-reanalyze *)
    List.iter (fun f ->
        if reanalyze_entry f then
          (* collect function entry for eager destabilization *)
          mark_node obsolete_entry f (FunctionEntry f)
        else
          (* collect function return for reluctant analysis *)
          mark_node obsolete_ret f (Function f)
      ) changed_funs;
    (* Primary changed unknowns from partially changed functions need only to be collected for eager destabilization when reluctant is off *)
    (* The return nodes of partially changed functions are collected in obsolete_ret for reluctant analysis *)
    (* We utilize that force-reanalyzed functions are always considered as completely changed (and not partially changed) *)
    List.iter (fun (f, pn, _) ->
        if not reluctant then (
          List.iter (fun n ->
              mark_node obsolete_prim f n
            ) pn
        )
        else
          mark_node obsolete_ret f (Function f)
      ) part_changed_funs;

    let obsolete = Seq.append (HM.to_seq_keys obsolete_entry) (HM.to_seq_keys obsolete_prim) |> List.of_seq in
    let reluctant = HM.to_seq_keys obsolete_ret |> List.of_seq in

    let marked_for_deletion = HM.create 103 in

    let dummy_pseudo_return_node f =
      (* not the same as in CFG, but compares equal because of sid *)
      Node.Statement ({Cil.dummyStmt with sid = Cilfacade.get_pseudo_return_id f})
    in
    let add_nodes_of_fun (functions: fundec list) (withEntry: fundec -> bool) =
      let add_stmts (f: fundec) =
        List.iter (fun s ->
            mark_node marked_for_deletion f (Statement s)
          ) f.sallstmts
      in
      List.iter (fun f ->
          if withEntry f then
            mark_node marked_for_deletion f (FunctionEntry f);
          mark_node marked_for_deletion f (Function f);
          add_stmts f;
          mark_node marked_for_deletion f (dummy_pseudo_return_node f)
        ) functions;
    in

    add_nodes_of_fun changed_funs reanalyze_entry;
    add_nodes_of_fun removed_funs (fun _ -> true);
    (* it is necessary to remove all unknowns for changed pseudo-returns because they have static ids *)
    let add_pseudo_return f un =
      let pseudo = dummy_pseudo_return_node f in
      if not (List.exists (Node.equal pseudo % fst) un) then
        mark_node marked_for_deletion f (dummy_pseudo_return_node f)
    in
    List.iter (fun (f,_,un) ->
        mark_node marked_for_deletion f (Function f);
        add_pseudo_return f un
      ) part_changed_funs;

    let delete = HM.to_seq_keys marked_for_deletion |> List.of_seq in

    let restart = match I.increment with
      | Some data ->
        let restart = ref [] in
        List.iter (fun g ->
            iter_vars getl getg g (fun v ->
                restart := `L v :: !restart
              ) (fun v ->
                restart := `G v :: !restart
              )
          ) data.restarting;
        !restart
      | None -> []
    in

    {obsolete; delete; reluctant; restart}

  let postmortem = function
    | FunctionEntry fd, c -> [(Function fd, c)]
    | _ -> []
end

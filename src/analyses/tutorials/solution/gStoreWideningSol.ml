open GoblintCil
open SimplifiedAnalysis
open GStoreWideningHelper

(**

  **********************************************************************************************************************
  **    THIS IS THE SOLUTION TO THIS TUTORIAL ANALYSIS, READING THIS BEFORE DOING THE TUTORIAL WILL SPOIL THE FUN.    **
  **                                          YOU HAVE BEEN WARNED.                                                   **
  **********************************************************************************************************************
*)


module Analysis: SimplifiedSpec = struct
  let name = "gStoreWideningSol"

  module I = GStoreWideningHelper.Intervals

  module D = MapDomain.MapBot (Basetype.Variables) (I)
  module C = Printable.Unit

  (** TODO: 2) Modify so that we store values for globals instead of always assuming they are top *)
  module V = Basetype.Variables
  module G = I

  let startstate = D.bot ()
  let startcontext = ()

  (* Evaluate a single variable given a local state *)
  let eval_varinfo man state v =
    if v.vglob &&  not (man.ask (Queries.TutorialEffectivelyLocal v))  then
      (* TODO: 2) Modify so that we get values for globals *)
      man.global v
    else
      D.find v state

  (* evaluate an expression given a local state, can remain unmodified *)
  let rec eval man (state: D.t) (e: exp) =
    try
      match e with
      | Const (CInt (i, ik, _)) ->
        const_int ik i
      | Lval (Var v, NoOffset) when GStoreWideningHelper.is_tracked_var v ->
        eval_varinfo man state v
      | CastE (_, t, e) ->
        cast_to_typ t (eval man state e)
      | UnOp (Neg, e, t) ->
        I.neg (cast_to_typ t (eval man state e))
      | UnOp (BNot, e, t) ->
        I.lognot (cast_to_typ t (eval man state e))
      | UnOp (LNot, e, t) ->
        begin match I.to_bool (eval man state e) with
          | Some b -> I.of_bool (ikind_of_typ t) (not b)
          | None -> top_of_typ t
        end
      | BinOp (op, e1, e2, t) ->
        eval_binop man state op e1 e2 t
      | _ ->
        top_of_exp e
    with
    | IntDomain.ArithmeticOnIntegerBot _
    | IntDomain.IncompatibleIKinds _
    | Cilfacade.TypeOfError _ ->
      top_of_exp e

  (* evaluation of binary operators, can remain unmodified *)
  and eval_binop man state op e1 e2 t =
    let ik = ikind_of_typ t in
    let v1 = cast_to_typ t (eval man state e1) in
    let v2 = cast_to_typ t (eval man state e2) in
    match op with
    | PlusA | PlusPI | IndexPI ->
      I.add v1 v2
    | MinusA | MinusPI | MinusPP ->
      I.sub v1 v2
    | Mult ->
      I.mul v1 v2
    | Div ->
      I.div v1 v2
    | Mod ->
      I.rem v1 v2
    | BAnd ->
      I.logand v1 v2
    | BOr ->
      I.logor v1 v2
    | BXor ->
      I.logxor v1 v2
    | Shiftlt ->
      I.shift_left v1 v2
    | Shiftrt ->
      I.shift_right v1 v2
    | Lt | Gt | Le | Ge | Eq | Ne ->
      let cmp =
        match op with
        | Lt -> I.lt v1 v2
        | Gt -> I.gt v1 v2
        | Le -> I.le v1 v2
        | Ge -> I.ge v1 v2
        | Eq -> I.eq v1 v2
        | Ne -> I.ne v1 v2
        | _ -> None
      in
      begin match cmp with
        | Some b -> I.of_bool ik b
        | None -> I.top_of ik
      end
    | LAnd | LOr ->
      begin match I.to_bool v1, I.to_bool v2 with
        | Some b1, Some b2 ->
          let b = if op = LAnd then b1 && b2 else b1 || b2 in
          I.of_bool ik b
        | _ -> I.top_of ik
      end

  let query man state (type a) (q: a Queries.t): a Queries.result =
    match q with
    | Queries.EvalInt e ->
      let ik = ikind_of_exp e in
      let v = eval man state e in
      begin match I.minimal v, I.maximal v with
        | Some l, Some u -> Queries.ID.of_interval ik (l, u)
        | _ -> Queries.Result.top q
      end
    | _ ->
      Queries.Result.top q

  let assign man state lval rval =
    match is_tracked_lval lval with
    | Some v ->
      if not v.vglob then
        D.add v (cast_to_typ v.vtype (eval man state rval)) state
      else
        (** TODO: 2) Modify so that we store values for globals *)
        (man.sideg v (cast_to_typ v.vtype (eval man state rval));
         if man.ask (Queries.TutorialEffectivelyLocal v) then
           D.add v (cast_to_typ v.vtype (eval man state rval)) state
         else
           state)
    | None ->
      state

  (** TODO: 1) raise Analyses.Deadcode if we branch on a condition that is known-to-be false *)
  (* Returns the state resulting when the expression `e` evaluates to `tv`, i.e, if `tv` is true we are considering the then
     branch, wheres if it is false, we are considering the else branch. *)
  let branch man state e tv =
    let e_evaluated_to_bool = I.to_bool (eval man state e) in
    match e_evaluated_to_bool with
    | Some e when e <> tv -> raise Analyses.Deadcode
    | _ -> state


  (* Glue code, does not need to be modified for this tutorial *)
  let set_lval_top state = function
    | Some (Var v, NoOffset) when is_tracked_var v && not v.vglob ->
      D.add v (I.top_of (ikind_of_typ v.vtype)) state
    | _ -> state

  let return _ state _ _ =
    state

  let body _ state f =
    List.fold_left (fun acc v ->
        if is_tracked_var v then
          D.add v (I.top_of (ikind_of_typ v.vtype)) acc
        else
          acc
      ) state f.slocals

  let enter man state _ fexp f args =
    List.fold_left2 (fun acc formal actual ->
        if is_tracked_var formal then
          D.add formal (cast_to_typ formal.vtype (eval man state actual)) acc
        else
          acc
      ) (D.bot ()) f.sformals args

  let combine _ state _ lval _ _ =
    set_lval_top state lval

  let special man state lval _ _ =
    set_lval_top state lval

  let context _ (_, c) _ _ =
    c

  let threadenter _ _ f _ =
    List.fold_left (fun acc v ->
        if is_tracked_var v then
          D.add v (I.top_of (ikind_of_typ v.vtype)) acc
        else
          acc
      ) (D.bot ()) f.sformals
end

module ThreadSet = ConcDomain.ThreadSet

module EffectivelyLocalAnalysis:SimplifiedSpec = struct
  let name = "effectivelyLocalSol"

  module D = Lattice.Unit
  module C = Printable.Unit

  (** TODO: 3) Modify so we store for each variable which thread ids are used to write to it *)
  module V = Basetype.Variables
  module G = ThreadSet

  let startstate = ()
  let startcontext = ()

  let assign man state lval rval =
    (* When the global initializers are evaluated, no threads exists yet *)
    if !AnalysisState.global_initialization then
      state
    else
      match is_tracked_lval lval with
      | Some v ->
        (* TODO: 3) check if this is a global variable and if it is, record the thread id *)
        if v.vglob then
          let tid = ThreadId.get_current_unlift (SimplifiedAnalysis.ask_of_man man) in
          let singleton_set = ThreadSet.singleton tid in
          (man.sideg v singleton_set; state)
        else
          state
      | None ->
        state

  let query man state (type a) (q: a Queries.t): a Queries.result =
    match q with
    | Queries.TutorialEffectivelyLocal v when not !AnalysisState.global_initialization ->
      (* TODO: 3) Get the current thread id, and check whether there is only one thread
         accessing this variable, and whether it is the current one *)
      let tid = ThreadId.get_current_unlift (SimplifiedAnalysis.ask_of_man man) in
      let singleton_set = ThreadSet.singleton tid in
      let writers = man.global v in
      ThreadSet.equal singleton_set writers
    | _ -> Queries.Result.top q

  let branch man state e tv = state

  let return _ state _ _ =
    state

  let body _ state f = ()

  let enter man state _ fexp f args = ()

  let combine _ state _ lval _ _ = ()
  let special man state lval _ _ = ()

  let context _ (_, c) _ _ =
    c

  let threadenter _ _ f _ = ()
end




let _ =
  MCPRegistry.registered_simplified_analysis (module Analysis:SimplifiedSpec);
  MCPRegistry.registered_simplified_analysis (module EffectivelyLocalAnalysis:SimplifiedSpec)

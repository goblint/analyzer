(** Family of analyses which provide symbolic locations for special library functions.
    Provides symbolic heap locations for dynamic memory allocations and symbolic thread
    identifiers for thread creation ([mallocWrapper], [threadCreateWrapper]).

    Provided heap locations are based on the node and thread ID.
    Provided thread identifiers are based solely the node.
    Considers wrapper functions and a number of unique heap locations
    or thread identifiers for additional precision. *)

open GoblintCil
open Analyses
open GobConfig
open ThreadIdDomain
module Q = Queries

include WrapperFunctionAnalysis0

(* Functor argument for determining wrapper and wrapped functions *)
module type WrapperArgs = sig
  val wrappers : unit -> string list
  val is_wrapped : LibraryDesc.special -> bool
end

(* The main analysis, generic to which functions are being wrapped. *)
module SpecBase (UniqueCount : Lattice.S with type t = int) (WrapperArgs : WrapperArgs) =
struct
  include IdentitySpec

  (* Use the previous CFG node (man.prev_node) for identifying calls to (wrapper) functions.
     For one, this is the node that typically contains the call as its statement.
     Additionally, it distinguishes two calls that share the next CFG node (man.node), e.g.:
     if (cond) { x = malloc(1); } else { x = malloc(2); }
     Introduce a function for this to keep things consistent. *)
  let node_for_man man = man.prev_node

  module NodeFlatLattice =
  struct
    include NodeFlatLattice
    let name () = "wrapper call"
  end

  module UniqueCount = UniqueCount
  module WrapperArgs = WrapperArgs

  (* Map for counting function call node visits up to n (of the current thread). *)
  module UniqueCallCounter =
  struct
    include MapDomain.MapBot_LiftTop(NodeFlatLattice)(UniqueCount)
    let name () = "unique calls"
  end

  (* Increase counter for given node. If it does not exist yet, create it. *)
  let add_unique_call counter node =
    let open UniqueCallCounter in
    let unique_call = `Lifted node in
    let count = find unique_call counter in
    if UniqueCount.is_top count then counter
    else remove unique_call counter |> add unique_call (count + 1)

  module D = Lattice.Prod (NodeFlatLattice) (UniqueCallCounter)
  include Analyses.ValueContexts(D)

  let wrappers = Hashtbl.create 13

  (* transfer functions *)

  let enter man (lval: lval option) fexp (f:fundec) (args:exp list) : (D.t * D.t) list =
    let wrapper_node, counter = man.local in
    let new_wrapper_node =
      if Hashtbl.mem wrappers f.svar.vname then
        match wrapper_node with
        (* if an interesting callee is called by an interesting caller, then we remember the caller context *)
        | `Lifted _ -> wrapper_node
        (* if an interesting callee is called by an uninteresting caller, then we remember the callee context *)
        | _         -> `Lifted (node_for_man man)
      else
        NodeFlatLattice.top () (* if an uninteresting callee is called, then we forget what was called before *)
    in
    let callee = (new_wrapper_node, counter) in
    [(man.local, callee)]

  let combine_env man lval fexp f args fc (_, counter) f_ask =
    (* Keep (potentially higher) counter from callee and keep wrapper node from caller *)
    let lnode, _ = man.local in
    (lnode, counter)

  let add_unique_call_man man =
    let wrapper_node, counter = man.local in
    wrapper_node,
    (* track the unique ID per call to the wrapper function, not to the wrapped function *)
    add_unique_call counter
      (match wrapper_node with `Lifted node -> node | _ -> node_for_man man)

  let special (man: (D.t, G.t, C.t, V.t) man) (lval: lval option) (f: varinfo) (arglist:exp list) : D.t =
    let desc = LibraryFunctions.find f in
    if WrapperArgs.is_wrapped @@ desc.special arglist then add_unique_call_man man else man.local

  let startstate v = D.bot ()

  let threadenter man ~multiple lval f args =
    (* The new thread receives a fresh counter *)
    [D.bot ()]

  let exitstate v = D.top ()

  type marshal = unit

  let init (_ : marshal option) =
    List.iter (fun wrapper -> Hashtbl.replace wrappers wrapper ()) (WrapperArgs.wrappers ())

end


module MallocWrapper = struct

  include SpecBase
      (MallocUniqueCount)
      (struct
        let wrappers () = get_string_list "ana.malloc.wrappers"

        let is_wrapped = function
          (* Alloca variables are out of scope and invalid when returned from a wrapper, but their calls must be counted nevertheless:
             otherwise, the variables of repeated calls at the same node would be considered to be a single one, see [IsMultiple]. *)
          | LibraryDesc.(Malloc _ | Calloc _ | Realloc _ | Alloca _) -> true
          | _ -> false
      end)

  module ThreadNode = struct
    include Printable.Prod3 (ThreadIdDomain.ThreadLifted) (Node) (UniqueCount)

    (* Description that gets appended to the varinfo-name in user output. *)
    let describe_varinfo (v: varinfo) (t, node, c) =
      let loc = UpdateCil.getLoc node in
      CilType.Location.show loc

    let name_varinfo (t, node, c) =
      let uniq_count =
        if not (GobConfig.get_bool "dbg.full-output") && UniqueCount.is_top c then
          Format.dprintf ""
        else
          Format.dprintf "(#%s)" (UniqueCount.show c)
      in
      let tid =
        if not (GobConfig.get_bool "dbg.full-output") && ThreadLifted.is_top t then
          Format.dprintf ""
        else
          Format.dprintf "@tid:%s" (ThreadLifted.show t)
      in
      Format.asprintf "(alloc@sid:%s%t%t)" (Node.show_id node) tid uniq_count

    let typ _ = GoblintCil.voidType
  end

  module NodeVarinfoMap = RichVarinfo.BiVarinfoMap.Make(ThreadNode)

  let name () = "mallocWrapper"

  (** Whether only [alloca] is called at a node. *)
  let is_alloca_node = function
    | `Lifted (Node.Statement {skind = Instr instrs; _}) ->
      let is_alloca = function
        | Call (_, Lval (Var f, NoOffset), args, _, _) when LibraryFunctions.is_special f ->
          begin match (LibraryFunctions.find f).special args with
            | Alloca _ -> true
            | _ -> false
          end
        | _ -> false
      in
      let calls = List.filter (function Call _ -> true | _ -> false) instrs in
      calls <> [] && List.for_all is_alloca calls
    | _ -> false

  let combine_env man lval fexp f args fc (_, callee_counter as au) f_ask =
    let node, counter = combine_env man lval fexp f args fc au f_ask in
    let _, caller_counter = man.local in
    if UniqueCallCounter.is_top callee_counter || UniqueCallCounter.equal callee_counter caller_counter then (node, counter)
    else
      (* The blocks which the callee allocated by [alloca] are gone, so only count those of the caller and its callers, as for local variables. *)
      let restore node _ counter =
        if is_alloca_node node then
          match UniqueCallCounter.find_opt node caller_counter with
          | Some count -> UniqueCallCounter.add node count counter
          | None -> UniqueCallCounter.remove node counter
        else counter
      in
      (node, UniqueCallCounter.fold restore counter counter)

  let query (man: (D.t, G.t, C.t, V.t) man) (type a) (q: a Q.t): a Q.result =
    let wrapper_node, counter = man.local in
    match q with
    | Q.AllocVar location ->
      let node = match wrapper_node with
        | `Lifted wrapper_node -> wrapper_node
        | _ -> node_for_man man
      in
      let count = UniqueCallCounter.find (`Lifted node) counter in
      let var = NodeVarinfoMap.to_varinfo (man.ask Q.CurrentThreadId, node, count) in
      var.vdecl <- UpdateCil.getLoc node; (* TODO: does this do anything bad for incremental? *)
      if location = Stack then var.vattr <- addAttribute (Attr ("stack_alloca", [])) var.vattr; (* If the call was for stack allocation, add an attr to mark the heap var *)
      `Lifted var
    | Q.IsHeapVar v ->
      NodeVarinfoMap.mem_varinfo v && not @@ hasAttribute "stack_alloca" v.vattr
    | Q.IsAllocVar v ->
      NodeVarinfoMap.mem_varinfo v
    | Q.IsMultiple v ->
      begin match NodeVarinfoMap.from_varinfo v with
        | Some (t, _, c) -> UniqueCount.is_top c ||
                            (match t with
                             | `Lifted tid -> not (Thread.is_unique tid)
                             | _ ->
                               (* The thread analysis may be completely disabled; in this case we fall back on checking whether the program has been single threaded since start *)
                               ThreadFlag.has_ever_been_multi (Analyses.ask_of_man man)
                            )
        | None -> false
      end
    | Q.IsUniqueInThread v ->
      begin match NodeVarinfoMap.from_varinfo v with
        | Some (`Lifted _, _, c) -> not (UniqueCount.is_top c)
        | _ -> false
      end
    | _ -> Queries.Result.top q

  type marshal = NodeVarinfoMap.marshal

  let init marshal =
    (* call init from SpecBase *)
    init None;
    NodeVarinfoMap.unmarshal marshal

  let finalize () =
    NodeVarinfoMap.marshal ()
end


module ThreadCreateWrapper = struct

  include SpecBase
      (ThreadCreateUniqueCount)
      (struct
        let wrappers () = get_string_list "ana.thread.wrappers"

        let is_wrapped = function
          | LibraryDesc.ThreadCreate _ -> true
          | _ -> false

      end)

  let name () = "threadCreateWrapper"

  let query (man: (D.t, G.t, C.t, V.t) man) (type a) (q: a Q.t): a Q.result =
    match q with
    | Q.ThreadCreateIndexedNode ->
      let wrapper_node, counter = man.local in
      let node = match wrapper_node with
        | `Lifted wrapper_node -> wrapper_node
        | _ -> node_for_man man
      in
      let count = UniqueCallCounter.find (`Lifted node) counter in
      `Lifted node, count
    | _ -> Queries.Result.top q

end

let _ = List.iter MCP.register_analysis [(module MallocWrapper); (module ThreadCreateWrapper)]

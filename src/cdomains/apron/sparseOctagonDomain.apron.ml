(** Sparse integer octagons, based on the sketch by M. Petter and H. Seidl.
    Apron environments name dimensions; the numerical representation is OCaml.

    [Oct] maintains tightly closed bounds on signed variables, storing binary
    bounds only when they improve on the intervals. [Form] handles affine
    expressions and [Expr] bounds mixed arithmetic. [Transfer] implements
    assignments and guards. [D] provides the relation-domain interface
    and manages Apron environments.

    @see <https://doi.org/10.1007/978-3-031-44245-2_21> M. Schwarz and
    H. Seidl, Octagons Revisited, in particular the assignment projections
    in section 6. *)
open GoblintCil
open GobApron

module Oct = struct
  module IntMap = Stdlib.Map.Make (Int)
  module IntSet = Stdlib.Set.Make (Int)
  module PairMap = Stdlib.Map.Make (struct
      type t = int * int
      let compare = Stdlib.compare
    end)

  (* Literal 2i denotes x_i, 2i+1 denotes -x_i. DBM row/column indices
     below use the same convention, but are local to one component. *)
  let pos x = 2 * x
  let neg x = x lxor 1
  let var x = x asr 1
  let is_negative x = x land 1 = 1
  let relabel_literal x v = pos v + (x land 1)
  let pair x y = if x < y then x,y else y,x

  type lhs = Unary of int | Binary of int * int [@@deriving ord, hash]
  type widening_basis = (lhs * Z.t) list option [@@deriving ord, hash]

  (** Every finite unary maximum is explicit. For different variables,
      the maximum of x+y is the stored entry, or U(x)+U(y) if absent.
      Here x and y are signed literals, so x-y is represented as x+(-y).
      An absent unary bound means positive infinity; an absent binary entry
      need not mean infinity.

      Binary keys are sorted literal pairs. The [neighbours] index is derived
      from the explicit pairs and records both directions. The maps are
      persistent, so copying is identity.

      [leq] compares only the closed bounds. [equal], [compare] and [hash]
      also include [widening_basis]. Otherwise hashconsing could merge states
      with identical bounds but different results on the next widening.
      When the bounds coincide, the order of arguments to [join] or [meet]
      can determine which basis survives.

      Bottom is represented outside [Oct]; inconsistent refinements raise
      [Inconsistent]. *)
  type t = {
    unary: Z.t IntMap.t;
    binary: Z.t PairMap.t;
    neighbours: IntSet.t IntMap.t;
    (* Constraints retained by the last widening, before tight closure.
       None for ordinary states. *)
    widening_basis: widening_basis;
  }
  let empty () = {unary=IntMap.empty; binary=PairMap.empty; neighbours=IntMap.empty; widening_basis=None}
  let is_top o = IntMap.is_empty o.unary && PairMap.is_empty o.binary
  let copy o = o
  let compare a b =
    let c = IntMap.compare Z.compare a.unary b.unary in
    if c <> 0 then c else
      let c = PairMap.compare Z.compare a.binary b.binary in
      if c <> 0 then c else compare_widening_basis a.widening_basis b.widening_basis
  let equal a b = compare a b = 0
  let hash o =
    let mix k b h = Hashtbl.hash (h,k,Z.hash b) in
    PairMap.fold mix o.binary (IntMap.fold mix o.unary (hash_widening_basis o.widening_basis))

  let unary o x = IntMap.find_opt x o.unary
  (* Optional bounds use [None] for positive infinity, including in the
     temporary dense matrices used by closure. *)
  let plus a b = Option.bind a (fun x -> Option.map (Z.add x) b)
  let implies bound c = Option.fold ~none:false ~some:(fun b -> Z.leq b c) bound

  (** Maximum of the sum of two signed literals, including the degenerate
      cases x+(-x)=0 and x+x=2x. *)
  let bound o x y =
    if x = neg y then Some Z.zero
    else if x = y then Option.map (fun b -> Z.add b b) (unary o x)
    else match PairMap.find_opt (pair x y) o.binary with
      | Some _ as b -> b
      | None -> plus (unary o x) (unary o y)

  let adjacent o x = Option.value ~default:IntSet.empty (IntMap.find_opt x o.neighbours)

  let add_constraint_vars lhs vars = match lhs with
    | Unary x -> var x :: vars
    | Binary (x,y) -> var x :: var y :: vars

  (* Follow explicit binary bounds through both signs of each variable. *)
  let connected_vars o seeds =
    let rec visit seen = function
      | [] -> seen
      | v::rest when IntSet.mem v seen -> visit seen rest
      | v::rest ->
        let push y l = var y :: l in
        let rest = IntSet.fold push (adjacent o (pos v)) rest in
        visit (IntSet.add v seen) (IntSet.fold push (adjacent o (neg (pos v))) rest)
    in
    visit IntSet.empty seeds

  let link f x y index =
    IntMap.update x (fun old ->
        let s = f y (Option.value ~default:IntSet.empty old) in
        if IntSet.is_empty s then None else Some s) index
  (* Insert a binary bound between distinct variables into a result being
     built. Bounds already implied by its intervals need no explicit entry.
     This only updates storage; callers are responsible for closure. *)
  let store o x y c =
    if implies (plus (unary o x) (unary o y)) c then o else
      {o with widening_basis=None; binary=PairMap.add (pair x y) c o.binary;
              neighbours=o.neighbours |> link IntSet.add x y |> link IntSet.add y x}
  let forget_lit o x =
    let binary, neighbours = IntSet.fold (fun y (m,i) ->
        PairMap.remove (pair x y) m, link IntSet.remove y x i)
        (adjacent o x) (o.binary, IntMap.remove x o.neighbours) in
    {unary=IntMap.remove x o.unary; binary; neighbours; widening_basis=None}
  (* Tight closure has already recorded consequences for surviving variables,
     so existentially eliminating v only requires deleting its two literals. *)
  let forget o v = forget_lit (forget_lit o (pos v)) (neg (pos v))

  let get o = function Unary x -> unary o x | Binary (x,y) -> bound o x y
  exception Inconsistent

  open struct
    type component = {
      literal_of_row: int array;
      (* distance[i,j] bounds literal_of_row[i] - literal_of_row[j]. *)
      distance: Z.t option array array;
    }

    (* Each variable occupies two consecutive rows, positive then negative. *)
    let opposite_row i = i lxor 1

    let load_component o lhs =
      (* A binary inequality may connect two previously separate components. *)
      let literal_of_row =
        IntSet.elements (connected_vars o (add_constraint_vars lhs []))
        |> List.concat_map (fun v -> let x = pos v in [x; neg x])
        |> Array.of_list
      in
      let distance = Array.map (fun x ->
          Array.map (fun y -> bound o x (neg y)) literal_of_row) literal_of_row in
      {literal_of_row; distance}

    (* A shortest path uses the new edge at most once unless it creates a
       negative cycle. Snapshot the prefix column and suffix row before updating. *)
    let insert_edge distance src dst weight =
      if implies distance.(dst).(src) (Z.pred (Z.neg weight)) then raise Inconsistent;
      let prefixes = Array.map (fun row -> Option.map (Z.add weight) row.(src)) distance in
      let suffixes = Array.copy distance.(dst) in
      Array.iteri (fun i -> function
          | None -> ()
          | Some prefix ->
            Array.iteri (fun j -> function
                | None -> ()
                | Some suffix ->
                  let candidate = Z.add prefix suffix in
                  if not (implies distance.(i).(j) candidate) then
                    distance.(i).(j) <- Some candidate) suffixes)
        prefixes

    let insert_constraint {literal_of_row; distance} lhs c =
      let row_of_literal x = BatArray.findi ((=) x) literal_of_row in
      match lhs with
      | Unary x ->
        (* x - (-x) <= 2c *)
        let i = row_of_literal x in
        insert_edge distance i (opposite_row i) (Z.add c c)
      | Binary (x,y) ->
        (* x + y <= c has two coherent edges. *)
        let i = row_of_literal x and j = row_of_literal y in
        insert_edge distance i (opposite_row j) c;
        insert_edge distance j (opposite_row i) c

    let write_back_component o {literal_of_row; distance} =
      let base = Array.fold_left forget_lit o literal_of_row in
      (* Round the doubled unary bounds down, including negative odd bounds. *)
      let unary_bounds = BatArray.fold_lefti (fun bounds i x ->
          match distance.(i).(opposite_row i) with
          | None -> bounds
          | Some b -> IntMap.add x (Z.shift_right b 1) bounds) base.unary literal_of_row in
      let intervals = {base with unary=unary_bounds} in
      let result = ref intervals in
      Array.iteri (fun i x ->
          (* Opposite rounded maxima must still admit an integer solution. *)
          if implies (plus (unary intervals x) (unary intervals (neg x))) Z.minus_one
          then raise Inconsistent;
          (* Store x+y only when it improves on the rebuilt intervals. *)
          for j = i + 1 to Array.length literal_of_row - 1 do
            let y = literal_of_row.(j) in
            match distance.(i).(opposite_row j) with
            | Some b when var x <> var y -> result := store !result x y b
            | _ -> ()
          done) literal_of_row;
      !result
  end

  (** Reclose just the connected component touched by a new inequality.
      Other components are independent: all cross-component bounds are
      precisely sums of unary maxima. Within the component use integer tight
      closure (Bagnara, Hill & Zaffanella): shortest paths, then round the
      doubled unary edges down before strengthening. The consistency test on
      rounded opposite bounds catches fractional-only solutions. *)
  let close o lhs c =
    let component = load_component o lhs in
    insert_constraint component lhs c;
    write_back_component o component

  (** Intersect with lhs <= c. Handle tautologies, repeated literals and
      isolated intervals directly; only relational updates need a local DBM. *)
  let rec assume o lhs c =
    if implies (get o lhs) c then o else match lhs with
      | Binary (x,y) when x = neg y -> raise Inconsistent
      | Binary (x,y) when x = y -> assume o (Unary x) (Z.shift_right c 1)
      | Unary x when IntSet.is_empty (adjacent o x) && IntSet.is_empty (adjacent o (neg x)) ->
        if implies (unary o (neg x)) (Z.pred (Z.neg c)) then raise Inconsistent;
        {o with unary=IntMap.add x c o.unary; widening_basis=None}
      | _ -> close o lhs c

  (** Intersect with lo <= lhs <= hi, omitting unbounded endpoints. *)
  let assume_range o lhs (lo,hi) =
    let o = Option.fold ~none:o ~some:(assume o lhs) hi in
    match lo with
    | None -> o
    | Some lo ->
      let opposite = match lhs with
        | Unary x -> Unary (neg x)
        | Binary (x,y) -> Binary (neg x, neg y)
      in
      assume o opposite (Z.neg lo)

  (** Enumerate a conjunction defining the octagon, without materializing
      binary bounds that follow from its intervals. *)
  let fold f o acc =
    PairMap.fold (fun (x,y) -> f (Binary (x,y))) o.binary
      (IntMap.fold (fun x -> f (Unary x)) o.unary acc)

  (** Meet and narrowing both take every bound of a component of [b] whose
      variables are unconstrained in [a]. Reuse such components directly:
      they are tightly closed and cross-component bounds are implicit sums
      of unary maxima. Use [add] for bounds that need individual processing. *)
  let refine_components a b ~add =
    (* Shared pairs already hold in [a], even if the intervals differ. *)
    if a.binary == b.binary then
      IntMap.fold (fun x c o -> add o (Unary x) c) b.unary a
    else
      let occurs x = IntMap.mem x a.unary || IntMap.mem x a.neighbours in
      let constrained_in_a x = occurs x || occurs (neg x) in
      (* Skip the component search if every endpoint is constrained in [a],
         including the case where [b] has no pairs. *)
      if IntMap.for_all (fun x _ -> constrained_in_a x) b.neighbours then
        fold (fun k c o -> add o k c) b a
      else
        let seed x _ vars = if constrained_in_a x then var x :: vars else vars in
        let shared_vars = IntMap.fold seed b.neighbours [] in
        let overlap = connected_vars b shared_vars in
        let in_overlap x = IntSet.mem (var x) overlap in

        (* [overlap] covers entire relational components. Isolated intervals
           have no neighbours, so check their variables directly as well. *)
        let add_unary x c ((o,remaining) as acc) =
          if constrained_in_a x || in_overlap x then
            add o (Unary x) c, IntMap.remove x remaining
          else acc
        in
        let result,independent_unary = IntMap.fold add_unary b.unary (a,b.unary) in

        (* The remaining components share no variables with [o]. At least one
           variable was unconstrained in [a], so [a]'s widening basis is stale. *)
        let merge_independent o binary neighbours =
          let unexpected_overlap _ _ _ = assert false in
          {unary=IntMap.union unexpected_overlap o.unary independent_unary;
           binary=PairMap.union unexpected_overlap o.binary binary;
           neighbours=IntMap.union unexpected_overlap o.neighbours neighbours;
           widening_basis=None}
        in
        if IntSet.is_empty overlap then
          merge_independent result b.binary b.neighbours
        else
          (* Both endpoints of a pair belong to the same component. *)
          let add_pair (x,y) c o =
            if in_overlap x then add o (Binary (x,y)) c else o
          in
          let result = PairMap.fold add_pair b.binary result in
          let binary = PairMap.filter (fun (x,_) _ -> not (in_overlap x)) b.binary in
          let neighbours = IntMap.filter (fun x _ -> not (in_overlap x)) b.neighbours in
          merge_independent result binary neighbours

  let meet a b =
    if a == b || is_top b then a
    else if is_top a then b
    else refine_components a b ~add:assume

  (* b's explicit constraints are a conjunction defining b. Checking only
     these is sufficient; a may imply one of them via two unary bounds. *)
  let leq a b =
    a == b ||
    (IntMap.for_all (fun x c -> implies (unary a x) c) b.unary &&
     PairMap.for_all (fun (x,y) c -> implies (bound a x y) c) b.binary)

  (** The octagonal hull takes the pointwise maximum of tight bounds.
      Besides existing binary entries, some formerly implicit bounds must
      become explicit: joining x<=0,y<=10 with x<=10,y<=0 retains x+y<=10,
      whereas the joined intervals alone would only give x+y<=20. *)
  let join_incomparable a b =
    (* [IntMap.merge] has no accumulator parameter. Local refs collect the
       candidate literals in the same traversal that builds the unary map. *)
    let rising = ref [] and falling = ref [] in
    let unary = IntMap.merge (fun x p q -> match p,q with
        | Some p, Some q ->
          if Z.lt p q then rising := x :: !rising;
          if Z.gt p q then falling := x :: !falling;
          Some (Z.max p q)
        | _ -> None) a.unary b.unary in
    let add (x,y) o =
      if var x = var y then o else match bound a x y, bound b x y with
        | Some p, Some q -> store o x y (Z.max p q)
        | _ -> o
    in
    let explicit pairs = PairMap.fold (fun k _ -> add k) pairs in
    let o = explicit b.binary (explicit a.binary {(empty ()) with unary}) in
    (* For implicit pairs max(p+r,q+s) = max(p,q)+max(r,s) unless
       both bounds are finite and their maxima come from opposite sides. *)
    List.fold_left (fun o x -> List.fold_left (fun o y -> add (x,y) o) o !falling) o !rising

  let join a b =
    if leq a b then b else if leq b a then a else join_incomparable a b

  let of_widening_basis basis =
    let closed = List.fold_left (fun o (lhs,c) -> assume o lhs c) (empty ()) basis in
    {closed with widening_basis=Some basis}

  (* Dropping an inequality can invalidate bounds derived from it. Rebuild
     its entire component and reuse the closed bounds of all other components.

     Every retained binary inequality was strictly tighter than the sum of
     its unary bounds in the initial hull. Widening can only weaken those
     unary bounds, so the inequality stays explicit in the neighbour index. *)
  let rebuild_affected_components source (rev_basis,dropped_vars) =
    let affected = connected_vars source dropped_vars in
    let unaffected = IntSet.fold (fun v o -> forget o v) affected source in
    let restore_constraint o (lhs,c) =
      (* Both endpoints of a binary inequality are in the same component,
         so checking the first is sufficient. *)
      let x = match lhs with Unary x | Binary (x,_) -> x in
      if IntSet.mem (var x) affected then assume o lhs c else o
    in
    let basis = List.rev rev_basis in
    let closed = List.fold_left restore_constraint unaffected basis in
    {closed with widening_basis=Some basis}

  (** The first strict widening keeps the explicit bounds of [join a b] that
      are unchanged from [a]. Subsequent widenings retain only the premises
      that [b] still implies. At fixed dimensions each further strict step
      removes at least one premise from this finite basis.

      Transfer and queries use the tight closure of the basis. For example,
      dropping a growing counter bound can leave [i+counter <= 100] and
      [i >= 5], which still imply [counter <= 95]. That consequence must
      not become an independent premise in the next widening. *)
  let widen a b =
    if leq b a then a else
      let select lhs c ~stable (kept,dropped_vars) =
        if stable then (lhs,c)::kept, dropped_vars
        else kept, add_constraint_vars lhs dropped_vars
      in
      match a.widening_basis with
      | None ->
        (* A stable pair may be implicit in a but explicit in the hull. *)
        let hull = join a b in
        fold (fun lhs c -> select lhs c ~stable:(get a lhs = Some c)) hull ([],[])
        |> rebuild_affected_components hull
      | Some basis ->
        (* Only retain premises that the incoming state still implies. *)
        List.fold_left (fun acc (lhs,c) ->
            select lhs c ~stable:(implies (get b lhs) c) acc) ([],[]) basis
        |> rebuild_affected_components a

  (** [narrow a b] adds explicit bounds of [b] that were infinite in [a].
      Closure may also tighten finite bounds, but every strict step reduces
      the number of unbounded templates.

      Skipping implicit pairs saves a quadratic scan but can cost precision.
      If [a] contains only [x <= 10], narrowing with [x <= 3, y <= 3, x+y <= 5]
      retains [x+y <= 5]. Tightening [x <= 3] to [x <= 2] makes the pair
      implicit in [b]. Only [y <= 3] is then added to [a], giving [x+y <= 13]. *)
  let narrow a b =
    if a == b || is_top b then a
    (* A strict refinement clears widening history, even when reusing all of [b]. *)
    else if is_top a then {b with widening_basis=None}
    else
      (* Test the original [a]: adding unary bounds can make a later pair
         finite without implying the tighter bound in [b]. *)
      let add o lhs c = if get a lhs = None then assume o lhs c else o in
      refine_components a b ~add

  (* Remap only the closed bounds, producing an octagon without widening history.
     Projection is deletion in a tightly closed octagon; implicit pairs remain implicit.
     [f] must be injective on retained variables; [None] eliminates a variable. *)
  let remap f o =
    let lit x = Option.map (relabel_literal x) (f (var x)) in
    let unary = IntMap.fold (fun x c m -> match lit x with None -> m | Some y -> IntMap.add y c m)
        o.unary IntMap.empty in
    PairMap.fold (fun (x,y) c r -> match lit x,lit y with
        | Some x, Some y -> store r x y c | _ -> r) o.binary {(empty ()) with unary}
  let dim_add (ch: Apron.Dim.change) o =
    (* Each insertion at or before v shifts it once, including repeated positions. *)
    let rename_dim v =
      let _, inserted = BatArray.pivot_split BatInt.ord ch.dim v in
      v + inserted
    in
    let renamed = remap (fun v -> Some (rename_dim v)) o in
    match o.widening_basis with
    | None -> renamed
    | Some basis ->
      let lit x = relabel_literal x (rename_dim (var x)) in
      let rename_lhs = function
        | Unary x -> Unary (lit x)
        | Binary (x,y) -> Binary (lit x, lit y)
      in
      {renamed with widening_basis=Some (List.map (fun (lhs,c) -> rename_lhs lhs,c) basis)}

  let dim_remove (ch: Apron.Dim.change) o =
    (* Start future widenings from the projected closure: a surviving bound
       can follow from basis constraints that mention a removed dimension. *)
    let project_dim v =
      let before, through = BatArray.pivot_split BatInt.ord ch.dim v in
      if before = through then Some (v - before) else None
    in
    remap project_dim o

  (** Octagonal image of [dst := src + [lo,hi]], where [dst] is a variable
      dimension and [src] a signed literal. An upper bound on [src+y] shifts
      by [hi]; one on [-src+y] shifts by [-lo].
      Implicit pairs follow from the shifted unary bounds. Read both sides
      from the pre-state, even when [src] is a literal of [dst]. *)
  let assign_offset_range o dst src (lo,hi) =
    let shift r x s = function
      | None -> r
      | Some k ->
        let r = match unary o s with
          | None -> r
          | Some b -> {r with unary=IntMap.add x (Z.add b k) r.unary}
        in
        let r = if var s = dst then r else store r x (neg s) k in
        IntSet.fold (fun y r -> if var y = dst then r else
                        store r x y (Z.add k (PairMap.find (pair s y) o.binary)))
          (adjacent o s) r
    in
    (* An identity assignment also preserves the widening basis. *)
    if src = pos dst && lo = Some Z.zero && hi = Some Z.zero then o else
      let r = shift (forget o dst) (pos dst) src hi in
      shift r (neg (pos dst)) (neg src) (Option.map Z.neg lo)
end

module VM = SharedFunctions.VarManagementOps (Oct)

(** Affine parts of Apron's integer expression trees. Collect coefficients
    before classifying a form, so repeated occurrences cancel, including
    in tests such as x+1 <= x. Unsupported arithmetic gives no refinement. *)
module Form = struct
  module M = Oct.IntMap

  (** Sum of coefficient * variable plus [c], with zero coefficients removed.
      Term keys are variable dimensions, rather than [Oct]'s signed literals. *)
  type t = {terms: Z.t M.t; c: Z.t}
  let const c = {terms=M.empty; c}
  let variable v = {terms=M.singleton v Z.one; c=Z.zero}
  let scale k f =
    if Z.equal k Z.zero then const Z.zero else
      {terms=M.map (Z.mul k) f.terms; c=Z.mul k f.c}
  let add a b =
    let combine _ x y = let z = Z.add x y in if Z.equal z Z.zero then None else Some z in
    {terms=M.union combine a.terms b.terms; c=Z.add a.c b.c}
  let minus a = scale Z.minus_one a
  let lit v k = if Z.sign k > 0 then Oct.pos v else Oct.neg (Oct.pos v)
  let of_lhs lhs =
    let signed_variable x =
      let v = Oct.var x in
      if Oct.is_negative x then minus (variable v) else variable v
    in
    match lhs with
    | Oct.Unary x -> signed_variable x
    | Oct.Binary (x,y) -> add (signed_variable x) (signed_variable y)

  (** Recognize a positive multiple of an octagonal template. Equal absolute
      coefficients allow, for example, 2x-2y+c to refine the bound on x-y. *)
  let template f = match M.bindings f.terms with
    | [v,k] -> Some (Oct.Unary (lit v k), Z.abs k)
    | [v,k; w,h] when Z.equal (Z.abs k) (Z.abs h) ->
      Some (Oct.Binary (lit v k,lit w h), Z.abs k)
    | _ -> None

  (** A sound upper bound, not a general affine optimizer. Use a relational
      bound for two-variable forms and interval arithmetic for larger forms. *)
  let upper o f =
    let weighted k b = if Z.equal k Z.zero then Some Z.zero else Option.map (Z.mul k) b in
    match M.bindings f.terms with
    | [v,k; w,h] ->
      (* Split the objective into a signed pair and the residual unary
         term, e.g. 3x-2y = 2(x-y)+x. This can give a finite answer even
         when the individual terms of the pair are unbounded. *)
      let x = lit v k and y = lit w h in
      let k = Z.abs k and h = Z.abs h in
      let common = Z.min k h in
      let residual = if Z.gt k h then weighted (Z.sub k h) (Oct.unary o x)
        else weighted (Z.sub h k) (Oct.unary o y) in
      Option.map (Z.add f.c) (Oct.plus (weighted common (Oct.bound o x y)) residual)
    | _ -> M.fold (fun v k acc ->
        Oct.plus acc (weighted (Z.abs k) (Oct.unary o (lit v k)))) f.terms (Some f.c)
  let interval o f = Option.map Z.neg (upper o (minus f)), upper o f

  (** Assume f <= limit, rounding toward minus infinity for integer division.
      For non-octagonal forms, retain necessary unary and binary consequences
      by bounding the remainder after extracting a positive template multiple. *)
  let assume_le pre f limit = match template f with
    | Some (lhs,k) -> Oct.assume pre lhs (Z.fdiv (Z.sub limit f.c) k)
    | None ->
      (* Even without a representable template, a lower bound on f can prove
         that the entire state violates the inequality. *)
      if Oct.implies (upper pre (minus f)) (Z.pred (Z.neg limit)) then raise Oct.Inconsistent;
      (* f = k*t + remainder and remainder >= -b imply
         t <= floor((limit+b)/k). Read all remainder bounds from the incoming
         state: this is one bounded pass, independent of projection order. *)
      let project refined lhs k =
        let remainder = add f (scale (Z.neg k) (of_lhs lhs)) in
        match upper pre (minus remainder) with
        | None -> refined
        | Some b -> Oct.assume refined lhs (Z.fdiv (Z.add limit b) k)
      in
      let terms = List.map (fun (v,k) -> lit v k, Z.abs k) (M.bindings f.terms) in
      let rec projections refined = function
        | [] -> refined
        | (x,k)::rest ->
          let refined = project refined (Oct.Unary x) k in
          (* Extract the common coefficient, leaving any excess in the
             remainder: e.g. 3x-2y+z = 2(x-y) + (x+z). *)
          let refined = List.fold_left (fun acc (y,h) ->
              project acc (Oct.Binary (x,y)) (Z.min k h)) refined rest in
          projections refined rest
      in
      projections pre terms

  (** Intersect both sides of lo <= f <= hi. The first refinement may
      tighten the remainder used to project the second inequality. *)
  let assume_range pre f (lo,hi) =
    let refined = Option.fold ~none:pre ~some:(assume_le pre f) hi in
    match lo with
    | None -> refined
    | Some l -> assume_le refined (minus f) (Z.neg l)
end

(** Mathematical integer intervals. Missing endpoints stand for -/+ infinity.
    C overflow is checked by [Convert] on the original expression tree. *)
module Range = struct
  module Finite = IntDomain0.IntervalArith (IntOps.BigIntOps)
  type t = Z.t option * Z.t option
  let point z = Some z, Some z
  let neg (lo,hi) = Option.map Z.neg hi, Option.map Z.neg lo
  let add (lo,hi) (lo',hi') = Oct.plus lo lo', Oct.plus hi hi'
  let excludes_zero (lo,hi) =
    GobOption.exists (fun l -> Z.sign l > 0) lo || GobOption.exists (fun h -> Z.sign h < 0) hi

  let mul a b =
    (* Any finite product extremum is attained at finite endpoints.
       For the whole line, zero suffices: its only bounded product is by zero. *)
    let finite_part = function
      | Some lo, Some hi -> lo,hi
      | Some z, None | None, Some z -> z,z
      | None,None -> Z.zero,Z.zero
    in
    let lo,hi = Finite.mul (finite_part a) (finite_part b) in
    (* A ray contributes +infinity iff the other factor can have its sign. *)
    let grows (lo,hi) (other_lo,other_hi) =
      (lo = None && Option.fold ~none:true ~some:(fun z -> Z.sign z < 0) other_lo) ||
      (hi = None && Option.fold ~none:true ~some:(fun z -> Z.sign z > 0) other_hi)
    in
    let unbounded_above a b = grows a b || grows b a in
    (if unbounded_above (neg a) b then None else Some lo),
    (if unbounded_above a b then None else Some hi)
end

module Expr = struct
  module M = Form.M
  type t = Affine of Form.t | Negative of t | Sum of t * t | Product of t * t

  let neg = function Affine f -> Affine (Form.minus f) | e -> Negative e
  let add a b = match a,b with
    | Affine f,Affine g -> Affine (Form.add f g)
    | _ -> Sum (a,b)
  let mul a b = match a,b with
    | Affine f,Affine g when M.is_empty f.terms -> Affine (Form.scale f.c g)
    | Affine f,Affine g when M.is_empty g.terms -> Affine (Form.scale g.c f)
    | _ -> Product (a,b)
  let rec parse env (e:Texpr1.expr) = match e with
    | Cst (Scalar s) -> Option.map (fun z -> Affine (Form.const z)) (SharedFunctions.int_of_scalar s)
    | Var v -> Some (Affine (Form.variable (Environment.dim_of_var env v)))
    | Unop (Neg,e,Int,_) -> Option.map neg (parse env e)
    | Binop (op,a,b,Int,_) ->
      (match op, parse env a, parse env b with
       | Add, Some a, Some b -> Some (add a b)
       | Sub, Some a, Some b -> Some (add a (neg b))
       | Mul, Some a, Some b -> Some (mul a b)
       | _ -> None)
    | _ -> None

  (** For each valuation, the expression equals [a*v + b] for some [a] in
      [coefficient] and [b] in [offset]. Both may depend on the valuation. *)
  type split = {coefficient: Range.t; offset: Range.t}

  (** Assignments and nonlinear equalities use one split per operand [v].
      Ordinary range queries need only the subtree ranges. *)
  type bounds = {range: Range.t; splits: split M.t Lazy.t}

  let rec bounds pre = function
    | Affine f ->
      let split v k =
        {coefficient=Range.point k;
         offset=Form.interval pre {f with terms=M.remove v f.terms}}
      in
      {range=Form.interval pre f; splits=lazy (M.mapi split f.terms)}
    | Negative e ->
      let e = bounds pre e in
      let negate {coefficient; offset} =
        {coefficient=Range.neg coefficient; offset=Range.neg offset}
      in
      {range=Range.neg e.range; splits=lazy (M.map negate (Lazy.force e.splits))}
    | Sum (l,r) ->
      let l = bounds pre l and r = bounds pre r in
      let sum _ left right = match left,right with
        | Some a,Some b ->
          Some {coefficient=Range.add a.coefficient b.coefficient;
                offset=Range.add a.offset b.offset}
        | Some a,None -> Some {a with offset=Range.add a.offset r.range}
        | None,Some b -> Some {b with offset=Range.add l.range b.offset}
        | None,None -> None
      in
      {range=Range.add l.range r.range;
       splits=lazy (M.merge sum (Lazy.force l.splits) (Lazy.force r.splits))}
    | Product (l,r) ->
      let l = bounds pre l and r = bounds pre r in
      let scale k {coefficient; offset} =
        {coefficient=Range.mul k coefficient; offset=Range.mul k offset}
      in
      let product _ left right = match left with
        (* If v occurs on both sides, keeping just its left occurrence
           symbolic is sound: r.range encloses r even when it depends on v. *)
        | Some split -> Some (scale r.range split)
        | None -> Option.map (scale l.range) right
      in
      {range=Range.mul l.range r.range;
       splits=lazy (M.merge product (Lazy.force l.splits) (Lazy.force r.splits))}
end

(** Numerical transfers on parsed expressions. Guard relations compare the
    expression with zero, as in Apron's [Tcons1]. *)
module Transfer : sig
  val assign : Oct.t -> dst:int -> Expr.t -> Oct.t

  (** [assume pre relation e] refines [pre] assuming [e] stands in [relation]
      to zero. A nonlinear equality can still imply affine bounds on its
      operands. Unsupported guards leave [pre] unchanged; a detected
      contradiction raises [Oct.Inconsistent]. *)
  val assume : Oct.t -> Tcons1.typ -> Expr.t -> Oct.t
end = struct
  type projection = {rhs_plus_operand: Range.t; rhs_minus_operand: Range.t}

  let apply_projections pre ~dst range operands ~project =
    let x = Oct.pos dst in
    let post = match Form.M.find_opt dst operands with
      | None -> Oct.forget pre dst
      | Some info ->
        (* RHS - old(dst) bounds the change even in relations with non-operands. *)
        Oct.assign_offset_range pre dst x (project dst info).rhs_minus_operand
    in
    let post = Oct.assume_range post (Oct.Unary x) range in
    Form.M.fold (fun v info post ->
        if v = dst then post else
          let {rhs_plus_operand; rhs_minus_operand} = project v info in
          let y = Oct.pos v in
          let post = Oct.assume_range post (Oct.Binary (x,y)) rhs_plus_operand in
          Oct.assume_range post (Oct.Binary (x,Oct.neg y)) rhs_minus_operand) operands post

  let assign pre ~dst = function
    | Expr.Affine f ->
      begin match Form.template f with
        | Some (Oct.Unary src,k) when Z.equal k Z.one ->
          Oct.assign_offset_range pre dst src (Range.point f.c)
        | _ ->
          let project v _ =
            let operand = Form.variable v in
            {rhs_plus_operand=Form.interval pre (Form.add f operand);
             rhs_minus_operand=Form.interval pre (Form.add f (Form.minus operand))}
          in
          apply_projections pre ~dst (Form.interval pre f) f.terms ~project
      end
    | e ->
      let bounds = Expr.bounds pre e in
      let project v {Expr.coefficient; offset} =
        let operand = Form.interval pre (Form.variable v) in
        (* For RHS in A*v+B, bound RHS +/- v as (A +/- 1)*v+B. *)
        let shifted k =
          let coefficient = Range.add coefficient (Range.point k) in
          Range.add (Range.mul coefficient operand) offset
        in
        {rhs_plus_operand=shifted Z.one; rhs_minus_operand=shifted Z.minus_one}
      in
      apply_projections pre ~dst bounds.range (Lazy.force bounds.splits) ~project

  let assume pre relation e = match relation,e with
    | Tcons1.EQ, Expr.Affine f -> Form.assume_range pre f (Range.point Z.zero)
    | EQ, e ->
      let bounds = Expr.bounds pre e in
      if Range.excludes_zero bounds.range then raise Oct.Inconsistent;
      (* Each split k*v + B = 0 with exact k gives an affine guard k*v in -B.
         All remainder intervals are evaluated in the same pre-state. *)
      let refine v {Expr.coefficient; offset} refined =
        match coefficient with
        | Some k, Some k' when Z.equal k k' && not (Z.equal k Z.zero) ->
          Form.assume_range refined (Form.scale k (Form.variable v)) (Range.neg offset)
        | _ -> refined
      in
      Form.M.fold refine (Lazy.force bounds.splits) pre
    | SUPEQ, Expr.Affine f -> Form.assume_le pre (Form.minus f) Z.zero
    | SUP, Expr.Affine f -> Form.assume_le pre (Form.minus f) Z.minus_one
    | DISEQ, Expr.Affine f ->
      (* Excluding zero is convex when zero is an endpoint. *)
      let lo,hi = Form.interval pre f in
      if lo = Some Z.zero then Form.assume_le pre (Form.minus f) Z.minus_one
      else if hi = Some Z.zero then Form.assume_le pre f Z.minus_one
      else pre
    | (SUPEQ | SUP | DISEQ | EQMOD _), _ -> pre
end

(** The outer option distinguishes bottom from an unbounded expression;
    the inner options are the possibly infinite lower and upper endpoints. *)
module Bounds = struct
  type t = VM.t
  let bound_texpr (t:t) e = Option.map (fun o ->
      match Expr.parse t.env (Texpr1.to_expr e) with
      | None -> None,None
      | Some e -> (Expr.bounds o e).range) t.d
end

(** Lift numerical operations to named environments. [d=None] denotes bottom.
    Tracking a variable imposes no numerical restriction. [is_top] holds
    for an unconstrained state in any environment, whereas [top ()] returns
    the unconstrained state over the empty environment.

    [meet] implements [unify]: it intersects constraints over the union of
    the two environments. For non-bottom [a], [leq a b] requires every
    variable in [a] to occur in [b] before checking numerical inclusion.
    Thus [meet a b] need not be below [a] when [b] introduces a variable. *)
module D = struct
  include Printable.Std
  include VM
  module V = RelationDomain.V
  module Bounds = Bounds
  module Convert = SharedFunctions.Convert (V) (Bounds) (struct let allow_global = true end) (SharedFunctions.Tracked)
  let name () = "sparseOctagons"
  let bot () = {env=empty_env; d=None}
  let top () = {env=empty_env; d=Some (Oct.empty ())}
  let is_bot = is_bot_env
  let is_top t = Option.fold ~none:false ~some:Oct.is_top t.d
  (* Infeasibility has the same meaning in every environment. Keep
     equality, hashing and ordering consistent with this bottom fast path. *)
  let equal a b = (is_bot a && is_bot b) || VM.equal a b
  let hash t = if is_bot t then 0 else VM.hash t
  let compare a b = match a.d,b.d with
    | Some x,Some y ->
      let c = List.compare Var.compare (vars a) (vars b) in
      if c = 0 then Oct.compare x y else c
    | None,None -> 0
    | None,_ -> -1
    | _,None -> 1
  let invariant t =
    let term x =
      Coeff.s_of_int (if Oct.is_negative x then 1 else -1), Environment.var_of_dim t.env (Oct.var x)
    in
    let constraint_ lhs c typ =
      (* Apron expects a nonnegative expression: lhs <= c becomes c-lhs >= 0. *)
      let terms = match lhs with Oct.Unary x -> [term x] | Binary (x,y) -> [term x;term y] in
      let cons = Lincons1.make (Linexpr1.make ~sparse:true t.env) typ in
      Lincons1.set_list cons terms (Some (Coeff.s_of_z c));
      cons
    in
    let collect o =
      Oct.fold (fun lhs c cs ->
          (* Pair opposite bounds by literal, before conversion to Apron:
             a variable name such as "2" can print just like a constant. *)
          let first, opposite = match lhs with
            | Unary x -> x, Oct.unary o (Oct.neg x)
            | Binary (x,y) -> x, Oct.PairMap.find_opt (Oct.pair (Oct.neg x) (Oct.neg y)) o.binary
          in
          if opposite <> Some (Z.neg c) then constraint_ lhs c Lincons1.SUPEQ :: cs
          (* Emit an equality only once, with its first variable on the left. *)
          else if Oct.is_negative first then constraint_ lhs c Lincons1.EQ :: cs
          else cs) o []
    in
    Option.fold ~none:[] ~some:collect t.d
  let show t = if is_bot t then "⊥" else if is_top t then "⊤" else
      String.concat " ∧ " (List.map Lincons1.show (invariant t))
  let pretty () t = Pretty.text (show t)
  let to_yojson t = `String (show t)
  let printXml f t = BatPrintf.fprintf f "<value><data>%s</data></value>" (XmlUtil.escape (show t))
  let map t f =
    try {t with d=Option.map f t.d} with Oct.Inconsistent -> {t with d=None}
  (* Dimension numbers are environment-local. Extend both operands to the
     same environment before comparing or combining their numerical maps. *)
  let aligned op a b =
    let env = if Environment.equal a.env b.env then a.env else Environment.lce a.env b.env in
    let a = dimchange2_add a env and b = dimchange2_add b env in
    try {env; d=op a.d b.d} with Oct.Inconsistent -> {env; d=None}
  let both f a b = Option.bind a (fun a -> Option.map (f a) b)
  let meet = aligned (both Oct.meet)
  let ascending f a b =
    if is_bot a then copy b else if is_bot b then copy a else aligned (both f) a b
  let join = ascending Oct.join
  let widen = ascending Oct.widen
  let narrow = aligned (both Oct.narrow)
  let unify = meet
  let leq a b = is_bot a ||
    (let cmp = Environment.cmp a.env b.env in
     (cmp = 0 || cmp = -1) &&
     match (dimchange2_add a b.env).d,b.d with
     | Some a,Some b -> Oct.leq a b | _ -> false)

  let pretty_diff () (a,b) =
    let name x = Var.to_string (Environment.var_of_dim b.env (Oct.var x)) in
    let explain lhs actual required =
      (* Put the first variable on the left with positive sign:
         -x+y <= c becomes x-y >= -c. *)
      let first,expr = match lhs with
        | Oct.Unary x -> x, name x
        | Binary (x,y) ->
          let op = if Oct.is_negative x = Oct.is_negative y then " + " else " - " in
          x, name x ^ op ^ name y
      in
      let op,normalize = if Oct.is_negative first then ">=", Z.neg else "<=", Fun.id in
      let bound () c = Pretty.dprintf "%s %s %s" expr op (Z.to_string (normalize c)) in
      match actual with
      | None -> Pretty.dprintf "missing bound: %a" bound required
      | Some c -> Pretty.dprintf "%a does not imply %a" bound c bound required
    in
    let diff left right =
      let exception Difference of Pretty.doc in
      let check lhs required () =
        let actual = Oct.get left lhs in
        if not (Oct.implies actual required) then
          raise_notrace (Difference (explain lhs actual required))
      in
      try Oct.fold check right (); Pretty.nil with Difference doc -> doc
    in
    if is_bot a then Pretty.nil
    else if is_bot b then Pretty.text "expected bottom, got a feasible state"
    else match List.find_opt (fun v -> not (mem_var b v)) (vars a) with
      | Some v -> Pretty.dprintf "%a is missing from the target environment" Var.pretty v
      | None ->
        let left = dimchange2_add a b.env in
        Option.value ~default:Pretty.nil (both diff left.d b.d)

  let forget_vars t vs = map t (fun o -> List.fold_left (fun o v ->
      if mem_var t v then Oct.forget o (Environment.dim_of_var t.env v) else o) o vs)
  let convert ask t e no_ov =
    try Expr.parse t.env (Convert.texpr1_expr_of_cil_exp ask t t.env e no_ov)
    with Convert.Unsupported_CilExp _ -> None
  (* The caller introduces assignment destinations with add_vars. *)
  let assign t v resolve_rhs =
    map t (fun pre ->
        let dst = Environment.dim_of_var t.env v in
        match resolve_rhs () with
        | Some rhs -> Transfer.assign pre ~dst rhs
        | None -> Oct.forget pre dst)
  let assign_exp ask t v e no_ov =
    assign t v (fun () -> convert ask t e no_ov)
  let assign_var t v src =
    assign t v (fun () ->
        if mem_var t src then Expr.parse t.env (Texpr1.Var src) else None)
  let parallel t pairs =
    map t (fun o ->
        (* Snapshot sources into private negative dimensions, never visible
           to Apron, so cycles and repeated sources use pre-state values. *)
        let staged = List.mapi (fun i (v,w) -> Environment.dim_of_var t.env v, -1-i, w) pairs in
        let zero = Range.point Z.zero in
        let o = List.fold_left (fun o (_,tmp,w) ->
            if mem_var t w then Oct.assign_offset_range o tmp (Oct.pos (Environment.dim_of_var t.env w)) zero
            else o) o staged in
        List.fold_left (fun o (v,tmp,_) ->
            Oct.forget (Oct.assign_offset_range o v (Oct.pos tmp) zero) tmp) o staged)
  let assign_var_parallel_with t vs =
    let r = parallel t vs in t.d <- r.d; t.env <- r.env
  let assign_var_parallel' t vs ws = parallel t (List.combine vs ws)
  let substitute_exp ask t v e no_ov =
    (* Preimage: rename the constrained post-value, equate it to the
       pre-state RHS, then existentially eliminate the post-value. *)
    map t (fun o ->
        let dst = Environment.dim_of_var t.env v in
        (* The current bounds on v describe its post-value and must not be used
           by conversion to simplify occurrences of v in the pre-state RHS. *)
        match convert ask (forget_vars t [v]) e no_ov with
        | Some (Expr.Affine f) ->
          let o = Oct.remap (fun i -> Some (if i=dst then -1 else i)) o in
          let diff = Form.add (Form.variable (-1)) (Form.minus f) in
          Oct.forget (Transfer.assume o Tcons1.EQ (Expr.Affine diff)) (-1)
        | _ -> Oct.forget o dst)

  (** Convert one CIL comparison to a guard for [Transfer.assume], taking
      [negate] and C overflow semantics into account. For example, [x < y]
      becomes [y - x > 0]. If conversion or parsing fails, keep [t]. *)
  let assert_atom ask t e negate no_ov =
    try
      let c = Convert.tcons1_of_cil_exp ask t t.env e negate no_ov in
      match Expr.parse t.env (Texpr1.to_expr (Tcons1.get_texpr1 c)) with
      | Some expr -> map t (fun pre -> Transfer.assume pre (Tcons1.get_typ c) expr)
      | None -> t
    with Convert.Unsupported_CilExp _ -> t

  (** Refine [t] for the branch where [e] is true (false if [negate]).
      Push negation through Boolean connectives. Apply conjuncts in sequence
      so the second can use the first's bounds; join the alternatives of a
      disjunction. Leaf comparisons are handled by [assert_atom]. *)
  let rec assert_constraint ask t e negate no_ov =
    let assert_ t e = assert_constraint ask t e negate no_ov in
    match e with
    | UnOp (LNot,e,_) -> assert_constraint ask t e (not negate) no_ov
    | BinOp (((LAnd | LOr) as op),l,r,_) ->
      if (op = LAnd) <> negate then assert_ (assert_ t l) r
      else join (assert_ t l) (assert_ t r)
    | _ -> assert_atom ask t e negate no_ov
  let env t = t.env
  let eval_interval _ = Bounds.bound_texpr

  (** Render inequalities and equalities without introducing C signed overflow.
      For example, comparing two long longs directly is safe even if their
      difference could overflow. Try placing the constant on either side. Omit
      a witness conjunct if neither placement fits the target C type. *)
  let cil_exp_of_lincons1 cons =
    let open Cil in
    let exception Unsupported in
    let longlong = TInt (ILongLong,[]) in
    let min_c,max_c = IntDomain.Size.range ILongLong in
    let integer = function
      | Coeff.Scalar s -> (match SharedFunctions.int_of_scalar s with Some z -> z | None -> raise Unsupported)
      | _ -> raise Unsupported
    in
    let fits lo hi = Z.leq min_c lo && Z.leq hi max_c in
    let side k terms =
      if not (fits k k) then None else
        let add acc (v,lo,hi) = Option.bind acc (fun (e,l,h) ->
            let l = Z.add l lo and h = Z.add h hi in
            if fits l h then Some (BinOp (PlusA,e,v,longlong),l,h) else None)
        in
        Option.map (fun (e,_,_) -> e)
          (List.fold_left add (Some (Const (CInt (k,ILongLong,None)),k,k)) terms)
    in
    (* Apron exposes [Lincons1.iter], but no fold, so collect the two sides
       through local refs in its callback. *)
    let positive = ref [] and negative = ref [] in
    try
      let op = match Lincons1.get_typ cons with
        | Lincons1.SUPEQ -> Ge
        | Lincons1.EQ -> Eq
        | _ -> raise Unsupported
      in
      (* get_cst copies a coefficient from the native expression and may
         allocate. Keep the expression live across that copy by reading its
         terms afterwards. *)
      let c = integer (Lincons1.get_cst cons) in
      Lincons1.iter (fun coeff v ->
          let k = integer coeff in
          if not (Z.equal k Z.zero) then begin
            let terms = if Z.equal k Z.one then positive else if Z.equal k Z.minus_one then negative
              else raise Unsupported in
            let vi = match V.to_cil_varinfo v with Some vi -> vi | None -> raise Unsupported in
            let lo,hi = IntDomain.Size.range (Cilfacade.get_ikind vi.vtype) in
            if not (fits lo hi) then raise Unsupported;
            terms := (mkCast ~kind:Explicit ~e:(Lval (var vi)) ~newt:longlong,lo,hi) :: !terms
          end) cons;
      let comparison l r = match side l !positive, side r !negative with
        | Some l,Some r -> Some (constFold false (BinOp (op,l,r,intType)))
        | _ -> None
      in
      (match comparison c Z.zero with None -> comparison Z.zero (Z.neg c) | e -> e)
    with Unsupported -> None
  (* Keep the old three-map layout for ordinary octagons in precision dumps.
     For widened values the saved basis determines the closure completely. *)
  type saved_octagon =
    | Closed of Z.t Oct.IntMap.t * Z.t Oct.PairMap.t * Oct.IntSet.t Oct.IntMap.t
    | Widened of (Oct.lhs * Z.t) list
  type marshal = string array * saved_octagon option
  let marshal t =
    let save (o:Oct.t) = match o.widening_basis with
      | None -> Closed (o.unary, o.binary, o.neighbours)
      | Some basis -> Widened basis
    in
    Array.of_list (List.map Var.to_string (vars t)), Option.map save t.d
  let unmarshal (names,d) =
    let load = function
      | Closed (unary,binary,neighbours) -> {Oct.unary; binary; neighbours; widening_basis=None}
      | Widened basis -> Oct.of_widening_basis basis
    in
    {env=Environment.make (Array.map Var.of_string names) [||]; d=Option.map load d}
  let relift t = t
end

module D2: RelationDomain.RD with type var = Var.t = struct
  include SharedFunctions.AssertionModule (D.V) (D) (struct let allow_global = false end)
  include D
end

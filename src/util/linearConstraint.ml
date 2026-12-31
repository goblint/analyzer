(** Linear constraints over integer variables. *)
type comparison = Eq | Ge | Gt | Ne

(** [sum (coefficient * variable) + constant comparison 0].
    Terms have nonzero integer coefficients. *)
type 'var t = {
  terms: (Z.t * 'var) list;
  constant: Z.t;
  comparison: comparison;
}

open GoblintCil.Pretty

(** For display, divide out common factors and move negative terms to the
    other side. Keep the first variable on the left for symmetric relations. *)
let pretty pretty_var () {terms; constant; comparison} =
  let gcd = List.fold_left (fun g (c, _) -> Z.gcd g c) (Z.abs constant) terms in
  let magnitude c = Z.to_string (Z.divexact (Z.abs c) gcd) in
  let summand () (c, v) =
    if Z.equal (Z.abs c) gcd then pretty_var () v
    else dprintf "%s·%a" (magnitude c) pretty_var v
  in
  let side terms include_constant =
    match terms, include_constant with
    | [], true -> text (magnitude constant)
    | [], false -> text "0"
    | _, true -> dprintf "%a + %s" (d_list " + " summand) terms (magnitude constant)
    | _, false -> d_list " + " summand () terms
  in
  let positive, negative = List.partition (fun (c, _) -> Z.sign c > 0) terms in
  let lhs = side positive (Z.sign constant > 0) in
  let rhs = side negative (Z.sign constant < 0) in
  let op = match comparison with Eq -> " = " | Ne -> " ≠ " | Ge -> " ≥ " | Gt -> " > " in
  match comparison, terms with
  | (Eq | Ne), (c, _) :: _ when Z.sign c < 0 -> rhs ++ text op ++ lhs
  | _ -> lhs ++ text op ++ rhs

let pretty_conjunction pretty_var () constraints =
  match List.of_seq constraints with
  | [] -> text "⊤"
  | cs -> dprintf "{%a}" (d_list " ∧ " (pretty pretty_var)) cs

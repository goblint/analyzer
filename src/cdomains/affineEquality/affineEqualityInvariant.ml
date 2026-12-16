(** Invariant export for the sparse and dense affine equality domains. *)
module Make
    (Rat: RatOps.RatOps)
    (Vector: Vector.Vector with type num := Rat.t)
    (Matrix: Matrix.Matrix with type num := Rat.t and type vec := Vector.t) =
struct
  (** Each row represents [sum (a_i * x_i) + b = 0], with [b] in the final
      column. Clear denominators across the whole row. *)
  let invariant_constraints ~include_one_var ~include_equalities ~var_of_dim matrix =
    match matrix with
    | None -> Seq.empty
    | Some _ when not include_equalities -> Seq.empty
    | Some m ->
      let constant_col = Matrix.num_cols m - 1 in
      let of_row row =
        let entries = Vector.to_sparse_list row in
        let denominator = List.fold_left (fun d (_, q) -> Z.lcm d (Rat.get_den q)) Z.one entries in
        let add (col, q) (terms, constant) =
          let coeff = Z.mul (Rat.get_num q) (Z.divexact denominator (Rat.get_den q)) in
          if col = constant_col then
            terms, coeff
          else
            (coeff, var_of_dim col) :: terms, constant
        in
        (* fold_right to keep up witness variable order *)
        let terms, constant = List.fold_right add entries ([], Z.zero) in
        if include_one_var || List.compare_length_with terms 2 >= 0 then
          Some LinearConstraint.{terms; constant; comparison = Eq}
        else
          None
      in
      Matrix.rows m |> Seq.filter_map of_row
end

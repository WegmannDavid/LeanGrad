import AutoGrad.Indexed.Indexed

instance VecIsIndexed {n : Nat} {α : Type} : Indexed (Vector α n) (Fin n) α where
  get v i := v.get i
  ofFnM f := Vector.ofFnM f

instance SelfIsIndexed {V : Type} : Indexed V Unit V where
  get v _ := v
  ofFnM f := do
    let v ← f ()
    pure v

instance ProdIsIndexed {C D I J V : Type} [αIndexed : Indexed C I V] [βIndexed : Indexed D J V] : Indexed (C × D) (I ⊕ J) V where
  get a ij :=
    match ij with
    | Sum.inl i => αIndexed.get a.fst i
    | Sum.inr j => βIndexed.get a.snd j
  ofFnM f := do
    let a ← αIndexed.ofFnM (fun i => f (Sum.inl i))
    let b ← βIndexed.ofFnM (fun j => f (Sum.inr j))
    pure (a, b)

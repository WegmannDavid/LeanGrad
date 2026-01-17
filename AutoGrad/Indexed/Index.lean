
class Index (I : Type) : Type 1 extends BEq I where
  iter {α : Type} : (I → α → α) → α → α

def Index.size (I : Type) [H :Index I] : Nat :=
  H.iter (fun _ acc => acc + 1) 0


def iterFin {n : Nat} {α : Type} (f : Fin n → α → α) (a : α) : α :=
  match n with
  | 0 => a
  | Nat.succ m => f (Fin.last m) (iterFin (λ i => f (Fin.castSucc i)) a)

instance EmptyIsIndex : Index Empty where
  iter _ a := a

instance UnitIsIndex : Index Unit where
  iter f a := f () a

instance SumIsIndex {I J : Type} [Index I] [Index J] : Index (I ⊕ J) where
  iter f a :=
    let a' := Index.iter (λ i acc => f (Sum.inl i) acc) a
    Index.iter (λ j acc => f (Sum.inr j) acc) a'

instance ProdIsIndex {I J : Type} [Index I] [Index J] : Index (I × J) where
  iter f a :=
    Index.iter (λ i acc =>
      Index.iter (λ j acc' => f (i, j) acc') acc) a

instance FinIsIndex : Index (Fin n) where
  iter := iterFin

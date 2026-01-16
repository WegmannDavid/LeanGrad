
class Index (I : Type) extends BEq I : Type 1 where
  iter {α : Type} : (I → α → α) → α → α

def Index.size (I : Type) [H :Index I] : Nat :=
  H.iter (fun _ acc => acc + 1) 0

def iterFin {n : Nat} {α : Type} (f : Fin n → α → α) (a : α) : α :=
  match n with
  | 0 => a
  | Nat.succ m => f (Fin.last m) (iterFin (λ i => f (Fin.castSucc i)) a)

instance EmptyIsIndex : Index Empty where
  iter f a := a

instance FinIsIndex : Index (Fin n) where
  iter := iterFin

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

class Indexed (α I β : Type) extends Index I where
  get : α → I → β
  ofFn : (I → β) → α
  ofFn_get (f : I → β) (i : I) : get (ofFn f) i = f i

  --Monad variant of ofFn
  ofFnM {m : Type → Type} [Monad m] : (I → m β) → m α

instance UnitIndexedByEmpty {α : Type} : Indexed Unit Empty α where
  get a e := nomatch e
  ofFn f := ()
  ofFn_get f e := nomatch e
  ofFnM f := pure ()

instance SelfIndexedByUnit {α : Type} : Indexed α Unit α where
  get a _ := a
  ofFn f := f ()
  ofFn_get f := by simp
  ofFnM f := do
    let a ← f ()
    pure a

instance VecIsIndexed {n : Nat} {α : Type} : Indexed (Vector α n) (Fin n) α where
  get v i := v.get i
  ofFn f := Vector.ofFn f
  ofFn_get f i := sorry

  ofFnM := Vector.ofFnM

instance ProdIsIndexed {I J α β γ : Type} [Indexed α I β] [Indexed γ J β] : Indexed (α × γ) (I ⊕ J) β where
  get a ij :=
    match ij with
    | Sum.inl i => Indexed.get a.fst i
    | Sum.inr j => Indexed.get a.snd j
  ofFn f :=
    (Indexed.ofFn (fun i => f (Sum.inl i)), Indexed.ofFn (fun j => f (Sum.inr j)))
  ofFn_get f ij :=
    match ij with
    | Sum.inl i => by simp [Indexed.ofFn_get]
    | Sum.inr j => by simp [Indexed.ofFn_get]

  ofFnM f := do
    let a ← Indexed.ofFnM (fun i => f (Sum.inl i))
    let b ← Indexed.ofFnM (fun j => f (Sum.inr j))
    pure (a, b)

def IndexedToString {α I β} [ToString β] [SI : ToString I] [αI : Indexed α I β] (a : α) : String :=
  "{" ++
  Index.iter (fun i acc =>
    acc ++ s!"{SI.toString i}: {αI.get a i}, ") "" ++
  "}"

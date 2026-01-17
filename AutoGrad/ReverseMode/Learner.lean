import AutoGrad.Indexed.Matrix
import AutoGrad.Data.Defs

-- A learner takes parameters of size p and inputs of size n to outputs of size m.
-- It also provides derivatives with respect to parameters and inputs:
-- dp p a i k is the derivative ∂ f (a)[k] / ∂ p[i]
-- dx p a j k is the derivative ∂ f (a)[k] / ∂ a[j]
structure Learner (P I A J B K : Type) [FData P I] [FData A J] [FData B K] where
  forwardOnly : P → A → B
  forwardAndReverseMode : P → A → (B × (I → K → Float) × (J → K → Float))

  totalflopsForwardOnly : Nat
  totalflopsForwardAndReverseMode : Nat

instance FDataUnit : FData Unit Empty where
  get _ i := nomatch i
  ofFnM _ := pure ()

def compose {P I A J B K Q L M C : Type}
  [FData P I] [FData A J] [FData B K] [FData Q L] [FData C M]
  (g : Learner Q L B K C M) (f : Learner P I A J B K) : Learner (P × Q) (I ⊕ L) A J C M :=
  { forwardOnly := λ (pq : P × Q) (a : A) =>
      let (p, q) := pq
      let b := f.forwardOnly p a
      g.forwardOnly q b
  , forwardAndReverseMode := λ (pq : P × Q) (a : A) =>
      let (p, q) := pq
      let (b, df_dp, df_da) := f.forwardAndReverseMode p a
      let (c, dg_dq, dg_db) := g.forwardAndReverseMode q b
      let dp : (I ⊕ L) → M → Float := λ
        | Sum.inl i, m => sum (fun k => dg_db k m * df_dp i k)
        | Sum.inr l, m => dg_dq l m
      let da : J → M → Float := λ j m => sum (fun k => dg_db k m * df_da j k)
      (c, dp, da)
  , totalflopsForwardOnly := f.totalflopsForwardOnly + g.totalflopsForwardOnly
  , totalflopsForwardAndReverseMode :=
      f.totalflopsForwardAndReverseMode +
      g.totalflopsForwardAndReverseMode +
      2 * (Index.size K) * (Index.size I + Index.size J) }

-- Notation for compositon of learners
infixl:80 " ⟪ " => compose
notation:80 "[" n "]⟪" f => (f : Learner _ _ _ _ (Vector Float n) (Fin n))
notation:80 g "⟪[" n "]" => (g : Learner _ _ (Vector Float n) (Fin n) _ _)
notation:80 g "⟨[" n "]⟨" f => (compose _ _ _ _ (Vector Float n) (Fin n) _ _ _ _ g f)


def linearLayer :
  Learner
    (Matrix Float m n) (Fin m × Fin n)
    (Vector Float n) (Fin n)
    (Vector Float m) (Fin m) :=
  { forwardOnly := fun W x => W * x
  , forwardAndReverseMode := fun W x =>
      let y := W * x
      let dp : (Fin m × Fin n) → (Fin m) → Float := fun (i, j) k =>
        if i = k then x.get j else 0
      let dx : (Fin n) → (Fin m) → Float := fun j k =>
        sum (fun i => if i = k then MatrixIsIndexed.get W (k, j) else 0)
      (y, dp, dx)
  , totalflopsForwardOnly := 2 * m * n - m
  , totalflopsForwardAndReverseMode := 2 * m * n + m * n + m * n }

def biasLayer {n : Nat} :
  Learner
    (Vector Float n) (Fin n)
    (Vector Float n) (Fin n)
    (Vector Float n) (Fin n) :=
  { forwardOnly := fun b x => Indexed.ofFn (fun i => b.get i + x.get i)
  , forwardAndReverseMode := fun b x =>
      let y := Indexed.ofFn (fun i => b.get i + x.get i)
      let dp : (Fin n) → (Fin n) → Float := fun i k =>
        if i = k then 1.0 else 0.0
      let dx : (Fin n) → (Fin n) → Float := fun j k =>
        if j = k then 1.0 else 0.0
      (y, dp, dx)
  , totalflopsForwardOnly := n
  , totalflopsForwardAndReverseMode := 2 * n }

def mapLayer [H : Indexed A I Float] (f : Float → Float) (f' : Float → Float) :
  Learner
    Unit Empty
    A I
    A I :=
  { forwardOnly := fun _ a => Indexed.ofFn (fun i => f (H.get a i))
  , forwardAndReverseMode := fun _ a =>
      let y := Indexed.ofFn (fun i => f (H.get a i))
      let dp : Empty → I → Float := fun e i => nomatch e
      let dx : I → I → Float := fun j i =>
        if i == j then f' (H.get a i) else 0
      (y, dp, dx)
  , totalflopsForwardOnly := Index.size I
  , totalflopsForwardAndReverseMode := 2 * Index.size I }

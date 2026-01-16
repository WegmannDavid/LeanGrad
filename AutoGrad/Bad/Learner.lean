import AutoGrad.Defs

-- A learner takes parameters of size p and inputs of size n to outputs of size m.
-- It also provides derivatives with respect to parameters and inputs:
-- dp p a i k is the derivative ∂ f (a)[k] / ∂ p[i]
-- dx p a j k is the derivative ∂ f (a)[k] / ∂ a[j]
structure Learner (P I A J B K : Type) [Indexed P I Float] [Indexed A J Float] [Indexed B K Float] where
  f : P → A → B
  dp : P → A → I → K → Float
  dx : P → A → J → K → Float

def compose {P I A J B K Q L M C : Type}
  [FData P I] [FData A J] [FData B K] [FData Q L] [FData C M]
  (g : Learner Q L B K C M) (f : Learner P I A J B K) : Learner (P × Q) (I ⊕ L) A J C M :=
  { f := fun ⟨ p, q ⟩ a => g.f q (f.f p a)
    dp := fun ⟨ p, q ⟩ a il m =>
      match il with
      | Sum.inl i => sum (fun k => g.dx q (f.f p a) k m * f.dp p a i k)
      | Sum.inr l => g.dp q (f.f p a) l m
    dx := fun ⟨ p, q ⟩ a j m =>
      sum (fun k => g.dx q (f.f p a) k m * f.dx p a j k) }

def scale :
  Learner
    Float Unit
    Float Unit
    Float Unit :=
  { f := fun p x => p * x
    dp := fun p x () k => x
    dx := fun p x () k => p }

def square :
  Learner
    Unit Empty
    Float Unit
    Float Unit
     :=
  { f := fun _ x => x * x
    dp := fun _ x e k => nomatch e
    dx := fun _ x () k => 2.0 * x }

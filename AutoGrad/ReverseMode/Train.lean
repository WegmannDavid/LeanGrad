import AutoGrad.ReverseMode.Learner
import AutoGrad.Data.Random

def meanSquaredErrorLoss {A I}
  [AI : Indexed A I Float] (target : A) : Learner
    Unit Empty
    A I
    Float Unit :=
  { forwardOnly := fun _ a =>
      let diff := Indexed.ofFn (fun i => AI.get a i - AI.get target i)
      let mse : Float := sum (fun i => AI.get diff i * AI.get diff i) / (Index.size I).toFloat
      mse
  , forwardAndReverseMode := fun _ a =>
      let diff := Indexed.ofFn (fun i => AI.get a i - AI.get target i)
      let mse : Float := sum (fun i => AI.get diff i * AI.get diff i) / (Index.size I).toFloat
      let dp : Empty → Unit → Float := fun e () => nomatch e
      let da : I → Unit → Float := fun j () =>
        (2.0 / (Index.size I).toFloat) * AI.get diff j
      (mse, dp, da)
  , totalflopsForwardOnly := 2 * Index.size I + 1
  , totalflopsForwardAndReverseMode := 2 * Index.size I + 1 + 2 * Index.size I }


def gradAndLoss [PI : Indexed P I Float] [Indexed A J Float] [Indexed B K Float]
 (f : Learner P I A J B K)
 (lossFn : B → Learner Unit Empty B K Float Unit)
 (p : P)
 (D : Dataset A J B K) : P × Float :=
  D.foldl
    (fun ⟨ pAcc, lossAcc ⟩ ⟨ a, b ⟩  =>
      let learnerWithLoss := lossFn b ⟪ f
      let (loss, dp, _) := learnerWithLoss.forwardAndReverseMode (p, ()) a
      let pAcc' := PI.ofFn (fun i =>
        (PI.get pAcc i) - (dp (Sum.inl i) ()))
      ⟨ pAcc', lossAcc + loss ⟩) (PI.ofFn (fun _ => 0.0), 0.0)

def gradientDescent [PI : Indexed P I Float] [Indexed A J Float] [Indexed B K Float]
 (f : Learner P I A J B K)
 (lossFn : B → Learner Unit Empty B K Float Unit)
 (initialParams : P)
 (D : Dataset A J B K)
 (learningRate : Float)
 (epochs : Nat) :
    IO (P × Float) := do
  let mut params := initialParams
  let mut finalLoss := 0.0
  for epoch in [0:epochs] do
    let (grads, loss) := gradAndLoss f lossFn params D
    finalLoss := loss
    params := PI.ofFn (fun i =>
      PI.get params i - learningRate * PI.get grads i)
    IO.println s!"Epoch {epoch + 1}, Loss: {loss}"
  return (params, finalLoss)

def stochasticGradientDescent [PI : Indexed P I Float] [Indexed A J Float] [Indexed B K Float]
 (f : Learner P I A J B K)
 (lossFn : B → Learner Unit Empty B K Float Unit)
 (initialParams : P)
 (D : Dataset A J B K)
 (batchSize : Nat)
 (learningRate : Float)
 (epochs : Nat) :
    IO (P × Float) :=
  if H : D.size = 0 then
    IO.println "Dataset is empty!" *> pure (initialParams, 0.0)
  else do
    let H : NeZero D.size := NeZero.mk H
    let mut params := initialParams
    let mut finalLoss := 0.0
    for epoch in [0:epochs] do
      let batchIndices : BatchIndicies D.size ← randBatch batchSize
      let batch : Dataset A J B K :=
        batchIndices.foldl (fun acc i => acc.push D[i]) #[]
      let (grads, loss) := gradAndLoss f lossFn params batch
      finalLoss := loss
      params := PI.ofFn (fun i =>
        PI.get params i - learningRate * PI.get grads i)
      IO.println s!"Epoch {epoch + 1}, Loss: {loss}"
    return (params, finalLoss)

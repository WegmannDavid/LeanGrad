import AutoGrad.Data.Defs

def randFloat (lo hi : Float) : IO Float := do
  let r ← IO.rand 0 UInt64.size
  return (lo + (hi - lo) * (r.toFloat / UInt64.size.toFloat))

def randFin (n : Nat) [NeZero n] : IO (Fin n) := do
  let r ← IO.rand 0 n
  return Fin.ofNat n r

def randIndexed (lo hi : Float) {I : Type} [H : FData α I] : IO α := do
  let f := fun _ => do
    let v ← randFloat lo hi
    return v
  H.ofFnM f


--generate a list of random batch indices
def randBatch {n : Nat} [NeZero n] (batchSize : Nat) : IO (BatchIndicies n) := do
  let mut indices : BatchIndicies n := []
  for _ in [0:batchSize] do
    let idx ← randFin n
    indices := .cons idx indices
  return indices

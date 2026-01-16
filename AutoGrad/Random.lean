import AutoGrad.Indexed

def randFloat (lo hi : Float) : IO Float := do
  let r ← IO.rand 0 UInt64.size
  return (lo + (hi - lo) * (r.toFloat / UInt64.size.toFloat))

def randIndexed (lo hi : Float) {I : Type} [H : Indexed α I Float] : IO α := do
  let f := fun i => do
    let v ← randFloat lo hi
    return v
  H.ofFnM f

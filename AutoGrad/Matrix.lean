import AutoGrad.Indexed
import AutoGrad.Defs

structure Matrix  (α : Type) (n m : Nat) where
  rows : Vector (Vector α m) n

instance MatrixIsIndexed {n m : Nat} {α : Type} : Indexed (Matrix α n m) (Fin n × Fin m) α where
  get M ij :=
    let (i, j) := ij
    (M.rows.get i).get j
  ofFn f :=
    Matrix.mk (Vector.ofFn (fun i => Vector.ofFn (fun j => f (i, j))))
  ofFn_get f ij :=
    let (i, j) := ij
    by sorry
  ofFnM f := do
    let rows ← Vector.ofFnM (fun i => Vector.ofFnM (fun j => f (i, j)))
    pure (Matrix.mk rows)

abbrev Matrix.ofFn {n m : Nat} {α : Type} (f : (Fin n × Fin m) → α) : Matrix α n m :=
  Indexed.ofFn f


instance MatrixHMul {n m p : Nat} {α : Type} [Mul α] [Add α] [Zero α] : HMul (Matrix α n m) (Matrix α m p) (Matrix α n p) where
  hMul A B := Matrix.ofFn (fun ⟨ i, j ⟩ => sum (fun k => MatrixIsIndexed.get A (i, k) * MatrixIsIndexed.get B (k, j)))

instance MarixVectorMul {n m : Nat} {α : Type} [Mul α] [Add α] [Zero α] : HMul (Matrix α n m) (Vector α m) (Vector α n) where
  hMul A x := Vector.ofFn (fun i => sum (fun j => MatrixIsIndexed.get A (i, j) * x.get j))

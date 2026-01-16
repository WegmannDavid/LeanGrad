import AutoGrad.Indexed

def sum {I α} [Index I] [Add α] [Zero α] (f : I → α) : α :=
  Index.iter (λ i acc => acc + f i) 0

def Dataset (A I B J) [Indexed A I Float] [Indexed B J Float] := Array (A × B)

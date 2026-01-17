import LeanGrad.Indexed.Index

def sum {I α} [Index I] [Add α] [Zero α] (f : I → α) : α :=
  Index.iter (λ i acc => acc + f i) 0

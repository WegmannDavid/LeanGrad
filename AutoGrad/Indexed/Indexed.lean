import AutoGrad.Indexed.Index

class Indexed (C : Type) (I V : outParam Type) extends Index I where
  get : C → I → V
  ofFnM {m : Type → Type} [Monad m] : (I → m V) → m C

def Indexed.ofFn {C I V : Type} [αIndexed : Indexed C I V] (f : I → V) : C :=
  Indexed.ofFnM f |> Id.run


instance IndexedToString [αIndexed : Indexed C I V] [ToString V] [ToString I] : ToString C where
  toString s :=
    "{" ++
      Index.iter (fun i acc =>
      acc ++ s!"{toString i}: {toString (Indexed.get s i)}, ") "" ++
    "}"

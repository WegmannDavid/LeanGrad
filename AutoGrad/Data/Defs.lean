import AutoGrad.Indexed.Instances

abbrev FData A I := Indexed A I Float

abbrev Dataset (A I B J) [FData A I] [FData B J] := Array (A × B)

abbrev BatchIndicies n := List (Fin n)

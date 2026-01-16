import AutoGrad.ReverseMode.Learner
import AutoGrad.ReverseMode.Train

def linearRegressionDataset1 : Dataset (Vector Float 1) (Fin 1) (Vector Float 1) (Fin 1) :=
  #[ (.ofFn (fun _ => 2.0), .ofFn (fun _ => 1.0))
   , (.ofFn (fun _ => 3.0), .ofFn (fun _ => 1.5))
   , (.ofFn (fun _ => 4.0), .ofFn (fun _ => 2.0))
   , (.ofFn (fun _ => 5.0), .ofFn (fun _ => 2.5))
   , (.ofFn (fun _ => 6.0), .ofFn (fun _ => 3.0)) ]

def linearRegressionDataset2 : Dataset (Vector Float 1) (Fin 1) (Vector Float 1) (Fin 1) :=
  #[ (.ofFn (fun _ => 1.0), .ofFn (fun _ => 3.0))
   , (.ofFn (fun _ => 2.0), .ofFn (fun _ => 5.0))
   , (.ofFn (fun _ => 3.0), .ofFn (fun _ => 7.0))
   , (.ofFn (fun _ => 4.0), .ofFn (fun _ => 9.0))
   , (.ofFn (fun _ => 5.0), .ofFn (fun _ => 11.0)) ]

def linearRegressionModel := [1]⟪ biasLayer ⟪ linearLayer ⟪[1]

def trainLinearRegressionModel1 : IO Unit := do
  let initialParams := Indexed.ofFn (fun _ => 0.0)
  let ⟨ finalParams, finalLoss ⟩ ← train
    linearRegressionModel
    meanSquaredErrorLoss
    initialParams
    linearRegressionDataset2
    (-0.01)
    100
  IO.println s!"Final parameters (dataset 2): {IndexedToString finalParams}"
  IO.println s!"Final loss (dataset 1): {finalLoss}"

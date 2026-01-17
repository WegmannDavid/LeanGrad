import AutoGrad.Data.MNIST
import AutoGrad.ReverseMode.Train


def linearMNISTModel1 := [10]⟪ linearLayer ⟪[28 * 28]
def linearMNISTModel2 := [10]⟪ @linearLayer 10 10 ⟪ linearLayer ⟪[28 * 28]

def relativeSize (numerator : Nat) (denominator : Nat) : Float :=
  numerator.toFloat / denominator.toFloat

def trainLinearMNISTModel : IO Unit := do
  let ops1 := linearMNISTModel1.totalflopsForwardAndReverseMode
  let ops2 := linearMNISTModel2.totalflopsForwardAndReverseMode
  let relOps12 := relativeSize ops2 ops1
  IO.println s!"Linear MNIST Model 1 FLOPS (forward + reverse): {ops1}"
  IO.println s!"Linear MNIST Model 2 FLOPS (forward + reverse): {ops2}"
  IO.println s!"Relative FLOPS Model 2 / Model 1: {relOps12}"

  let images ← loadMNISTImages "Data/MNIST/train-images-idx3-ubyte"
  let labels ← loadMNISTLabels "Data/MNIST/train-labels-idx1-ubyte"
  let dataset : MNISTDataSet := images.zip labels

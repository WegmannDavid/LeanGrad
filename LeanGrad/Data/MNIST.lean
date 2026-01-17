
--load MNIST data from binary files located at Data/MNIST
import LeanGrad.Data.Defs

abbrev MNISTImage : Type := Vector Float (28 * 28)
abbrev MNISTLabel : Type := Vector Float 10

abbrev MNISTDataSet : Type := Dataset MNISTImage (Fin (28 * 28)) MNISTLabel (Fin 10)

def displayMNISTPixel (pixelValue : Float) : IO Unit := do
  if pixelValue > 0.5 then
    IO.print "##"
  else if pixelValue > 0.2 then
    IO.print ".."
  else
    IO.print "  "

def displayMNISTImage (img : MNISTImage) : IO Unit := do
  -- loop over Fin (28 * 28) where the variable i : Fin (28 * 28)
  for i in List.finRange (28 * 28) do
    displayMNISTPixel (img.get i)
    if (i.val + 1) % 28 == 0 then
      IO.println ""
  IO.println ""

def readUInt32BE (h : IO.FS.Handle) : IO UInt32 := do
  let bytes ← h.read 4
  return bytes[0]!.toUInt32 <<< 24 ||| bytes[1]!.toUInt32 <<< 16 ||| bytes[2]!.toUInt32 <<< 8 ||| bytes[3]!.toUInt32

def readNextImage (h : IO.FS.Handle) : IO MNISTImage := do
  let mut imgData : Vector Float (28 * 28) := Vector.ofFn (fun _ => 0.0)
  for i in List.finRange (28 * 28) do
    let byteArray ← h.read 1
    let byte := byteArray[0]!
    imgData := imgData.set i (byte.toFloat / 255.0)
  return imgData

def loadMNISTImages (path : String) : IO (Array MNISTImage) := do
  let file ← IO.FS.Handle.mk path IO.FS.Mode.read
  let _ ← readUInt32BE file -- magic number
  let numImages ← readUInt32BE file
  let _ ← readUInt32BE file -- skip number of rows
  let _ ← readUInt32BE file -- skip number of columns
  let mut images : Array MNISTImage := #[]
  for _ in [0:numImages.toNat] do
    let imgData ← readNextImage file
    images := images.push imgData
  return images

def readNextLabel (h : IO.FS.Handle) : IO MNISTLabel := do
  let byteArray ← h.read 1
  let byte := byteArray[0]!
  let mut labelVec : MNISTLabel := Vector.ofFn (fun _ => 0.0)
  labelVec := labelVec.set! (byte.toNat) 1.0
  return labelVec

def loadMNISTLabels (path : String) : IO (Array MNISTLabel) := do
  let file ← IO.FS.Handle.mk path IO.FS.Mode.read
  let _ ← readUInt32BE file -- magic number
  let numLabels ← readUInt32BE file
  let mut labels : Array MNISTLabel := #[]
  for _ in [0:numLabels.toNat] do
    let labelVec ← readNextLabel file
    labels := labels.push labelVec
  return labels

def loadTrainingMNISTDataSet : IO MNISTDataSet := do
  IO.println "Loading MNIST training set..."
  let images ← loadMNISTImages "LeanGrad/Data/MNIST/train-images-idx3-ubyte"
  let labels ← loadMNISTLabels "LeanGrad/Data/MNIST/train-labels-idx1-ubyte"
  IO.println "Done."
  return Array.zip images labels

def loadTestMNISTDataSet : IO MNISTDataSet := do
  IO.println "Loading MNIST test set..."
  let images ← loadMNISTImages "LeanGrad/Data/MNIST/t10k-images-idx3-ubyte"
  let labels ← loadMNISTLabels "LeanGrad/Data/MNIST/t10k-labels-idx1-ubyte"
  IO.println "Done."
  return Array.zip images labels

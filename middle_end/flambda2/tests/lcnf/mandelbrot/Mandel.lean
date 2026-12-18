/-
                                   OxCaml
                                Jane Street

                                MIT License

  Copyright (c) 2026 Jane Street Group LLC
  opensource-contacts@janestreet.com

  Permission is hereby granted, free of charge, to any person obtaining a
  copy of this software and associated documentation files (the "Software"),
  to deal in the Software without restriction, including without limitation
  the rights to use, copy, modify, merge, publish, distribute, sublicense,
  and/or sell copies of the Software, and to permit persons to whom the
  Software is furnished to do so, subject to the following conditions:

  The above copyright notice and this permission notice shall be included
  in all copies or substantial portions of the Software.

  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
  THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
  FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
  DEALINGS IN THE SOFTWARE.
-/

/-! The Mandelbrot set, computed in parallel and coloured using the histogram
of the smooth escape count. `render` and `renderZoom` return the pixels as
bytes, three per pixel, row by row. Assembling an image file is left to the
caller.
-/

namespace Mandel

/-- The view: `spanX` is the width of the picture in the complex plane, and
each pixel averages `samples * samples` points. -/
structure View where
  width : Nat
  height : Nat
  maxIter : Nat
  centreX : Float
  centreY : Float
  spanX : Float
  samples : Nat

/-- Converts a count to a float. Counts here are far below `2 ^ 64`, and this
conversion is a single machine instruction, whereas `Float.ofNat` is a
general decimal conversion. -/
@[inline] def float (n : Nat) : Float := n.toUInt64.toFloat

/-- Iterates `z := z * z + c` from `x + i y` at most `fuel` more times. This
is written as a recursive function of floats, and not as a loop with mutable
variables, so that no float is boxed. -/
def iterate (cx cy bailout : Float) (maxIter : Nat) :
    Nat → Float → Float → Float
  | 0, _, _ => -1.0
  | fuel + 1, x, y =>
    let x2 := x * x
    let y2 := y * y
    if x2 + y2 > bailout then
      float (maxIter - fuel) - Float.log2 (0.5 * Float.log (x2 + y2))
    else iterate cx cy bailout maxIter fuel (x2 - y2 + cx) ((x + x) * y + cy)

/-- The smooth escape count of the point `cx + i cy`. This is the number of
iterations, made continuous according to how far the point had escaped. The
result is `-1` for a point that does not escape. -/
def escape (cx cy : Float) (maxIter : Nat) : Float :=
  -- Points of the main cardioid and of the largest disc never escape.
  let x' := cx - 0.25
  let q := x' * x' + cy * cy
  if q * (q + x') <= 0.25 * cy * cy then -1.0
  else if (cx + 1.0) * (cx + 1.0) + cy * cy <= 0.0625 then -1.0
  else iterate cx cy 65536.0 maxIter maxIter 0.0 0.0

/-- The escape counts of one row of sample points. -/
def sampleRow (v : View) (row : Nat) : FloatArray := Id.run do
  let columns := v.width * v.samples
  let rows := v.height * v.samples
  let step := v.spanX / float columns
  let left := v.centreX - 0.5 * v.spanX
  let top := v.centreY + 0.5 * step * float rows
  let cy := top - (float row + 0.5) * step
  let mut out := FloatArray.emptyWithCapacity columns
  for column in [0:columns] do
    let cx := left + (float column + 0.5) * step
    out := out.push (escape cx cy v.maxIter)
  return out

def bins : Nat := 4096

/-- The factor by which the logarithm of an escape count is multiplied to place
the count in a bin. -/
def binScale (v : View) : Float :=
  float bins / Float.log (2.0 + float v.maxIter)

/-- The position of an escape count among the bins. Counts are spread
according to their logarithm, since most of the picture escapes early. -/
def binPosition (scale count : Float) : Float :=
  min (max (Float.log (1.0 + count) * scale) 0.0) (float bins - 0.001)

/-- Adds the escaping samples of a row to a histogram. -/
def countRow (scale : Float) (row : FloatArray) (histogram : Array Nat) :
    Array Nat := Id.run do
  let mut histogram := histogram
  for count in row do
    if count >= 0.0 then
      let bin := (binPosition scale count).toUSize.toNat
      histogram := histogram.modify bin (· + 1)
  return histogram

/-- All the rows of sample points and the histogram of their escape counts,
in bands computed by parallel tasks. -/
def sampleRows (v : View) (bands : Nat) : Array FloatArray × Array Nat :=
  let rows := v.height * v.samples
  let perBand := (rows + bands - 1) / bands
  let scale := binScale v
  let tasks := (List.range bands).map fun band =>
    Task.spawn fun _ => Id.run do
      let mut out : Array FloatArray := #[]
      let mut histogram := Array.replicate bins 0
      for row in [band * perBand : min rows ((band + 1) * perBand)] do
        let samples := sampleRow v row
        histogram := countRow scale samples histogram
        out := out.push samples
      return (out, histogram)
  tasks.foldl
    (fun (all, histogram) task =>
      let (rows, counts) := task.get
      (all ++ rows, Array.zipWith (· + ·) histogram counts))
    (#[], Array.replicate bins 0)

/-- For each bin, the number of escaping samples in the bins before it. -/
def cumulative (histogram : Array Nat) : Array Nat × Nat := Id.run do
  let mut before := Array.emptyWithCapacity (bins + 1)
  let mut total := 0
  for n in histogram do
    before := before.push total
    total := total + n
  return (before.push total, total)

/-- The fraction of the escaping samples that escape sooner than this one.
Colouring by this fraction gives every colour the same share of the
picture. -/
def rank (scale : Float) (before : Array Nat) (total : Nat) (count : Float) :
    Float :=
  let position := binPosition scale count
  let bin := position.toUSize.toNat
  let within := position - float bin
  let low := float before[bin]!
  let high := float before[bin + 1]!
  (low + within * (high - low)) / float (max total 1)

/-- A colour, or a sum of colours. The fields are floats, which are stored
unboxed in a structure. -/
structure Colour where
  r : Float
  g : Float
  b : Float

def Colour.black : Colour := ⟨0.0, 0.0, 0.0⟩

def Colour.add (c d : Colour) : Colour := ⟨c.r + d.r, c.g + d.g, c.b + d.b⟩

/-- A control point of the gradient. -/
structure Stop where
  position : Float
  colour : Colour

/-- The gradient, which is cyclic: indigo, violet, blue, sea green, a pale
mint and a deep green. -/
def gradient : Array Stop :=
  #[⟨0.0, ⟨18.0, 8.0, 58.0⟩⟩, ⟨0.2, ⟨112.0, 48.0, 190.0⟩⟩,
    ⟨0.4, ⟨52.0, 108.0, 232.0⟩⟩, ⟨0.58, ⟨38.0, 198.0, 168.0⟩⟩,
    ⟨0.75, ⟨214.0, 250.0, 222.0⟩⟩, ⟨0.88, ⟨18.0, 104.0, 72.0⟩⟩,
    ⟨1.0, ⟨18.0, 8.0, 58.0⟩⟩]

/-- The colour at `p`, which is between zero and one, searching from stop `i`
onwards. The colour is eased between the two surrounding stops so that the
gradient has no visible corners. -/
def colourFrom (p : Float) (i : Nat) : Colour :=
  if h : i + 1 < gradient.size then
    let low := gradient[i]
    let high := gradient[i + 1]
    if p <= high.position then
      let t := (p - low.position) / (high.position - low.position)
      let s := t * t * (3.0 - 2.0 * t)
      ⟨low.colour.r + s * (high.colour.r - low.colour.r),
       low.colour.g + s * (high.colour.g - low.colour.g),
       low.colour.b + s * (high.colour.b - low.colour.b)⟩
    else colourFrom p (i + 1)
  else Colour.black

/-- The colour at a position around the gradient. -/
def colour (position : Float) : Colour :=
  colourFrom (position - position.floor) 0

/-- The colour of a sample. Samples inside the set are black. Outside the set,
the gradient is traversed `cycles` times from the earliest escape to the
latest. -/
def sampleColour (scale : Float) (before : Array Nat) (total : Nat)
    (cycles : Float) (count : Float) : Colour :=
  if count < 0.0 then Colour.black
  else colour (cycles * rank scale before total count)

def toByte (x : Float) : UInt8 := (min (max x 0.0) 255.0).round.toUInt8

/-- Adds one row of pixels, each the average of its samples, to `out`. -/
def pixelRow (v : View) (rows : Array FloatArray) (before : Array Nat)
    (total : Nat) (scale cycles : Float) (y : Nat) (out : ByteArray) :
    ByteArray := Id.run do
  let n := v.samples
  let weight := 1.0 / float (n * n)
  let mut out := out
  for x in [0:v.width] do
    let mut sum := Colour.black
    for dy in [0:n] do
      let row := rows[y * n + dy]!
      for dx in [0:n] do
        sum := sum.add
          (sampleColour scale before total cycles row[x * n + dx]!)
    out := ((out.push (toByte (sum.r * weight))).push
      (toByte (sum.g * weight))).push (toByte (sum.b * weight))
  return out

/-- The picture, as `3 * width * height` bytes. Bands of sample rows are
computed by `bands` tasks, each of which builds its own histogram. The
histograms are summed, and bands of pixel rows are then coloured by another
set of tasks. -/
def renderView (v : View) (bands : Nat) (cycles : Float) : ByteArray :=
  let (rows, histogram) := sampleRows v bands
  let (before, total) := cumulative histogram
  let scale := binScale v
  let perBand := (v.height + bands - 1) / bands
  let tasks := (List.range bands).map fun band =>
    Task.spawn fun _ => Id.run do
      let mut out := ByteArray.emptyWithCapacity (3 * v.width * perBand)
      for y in [band * perBand : min v.height ((band + 1) * perBand)] do
        out := pixelRow v rows before total scale cycles y out
      return out
  tasks.foldl (fun all task => all ++ task.get)
    (ByteArray.emptyWithCapacity (3 * v.width * v.height))

/-- The classic view of the whole set. -/
def render (width height maxIter samples bands : Nat) : ByteArray :=
  renderView
    { width, height, maxIter, samples, centreX := -0.75, centreY := 0.0,
      spanX := 3.6 } bands 1.75

/-- A view into the valley between the main cardioid and the disc to its
left, about seventy thousand times closer, where the spirals are. -/
def renderZoom (width height maxIter samples bands : Nat) : ByteArray :=
  renderView
    { width, height, maxIter, samples, centreX := -0.743643887037151,
      centreY := 0.131825904205330, spanX := 0.000051 } bands 5.0

end Mandel

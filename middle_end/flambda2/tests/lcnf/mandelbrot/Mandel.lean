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

/-! The Mandelbrot set, computed in parallel and coloured by the histogram of
the smooth escape count. `render` gives the pixels as bytes, three per pixel,
row by row; assembling an image file is left to the caller. -/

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

/-- The smooth escape count of the point `cx + i cy`: the number of
iterations, made continuous by how far the point had escaped. A point that
does not escape gives `-1`. -/
def escape (cx cy : Float) (maxIter : Nat) : Float := Id.run do
  -- Points of the main cardioid and of the largest disc never escape.
  let x' := cx - 0.25
  let q := x' * x' + cy * cy
  if q * (q + x') <= 0.25 * cy * cy then return -1.0
  if (cx + 1.0) * (cx + 1.0) + cy * cy <= 0.0625 then return -1.0
  let mut x := 0.0
  let mut y := 0.0
  let mut i := 0
  while i < maxIter do
    let x2 := x * x
    let y2 := y * y
    if x2 + y2 > 65536.0 then
      return i.toFloat + 1.0 - Float.log2 (0.5 * Float.log (x2 + y2))
    y := 2.0 * x * y + cy
    x := x2 - y2 + cx
    i := i + 1
  return -1.0

/-- The escape counts of one row of sample points. -/
def sampleRow (v : View) (row : Nat) : FloatArray := Id.run do
  let columns := v.width * v.samples
  let rows := v.height * v.samples
  let step := v.spanX / columns.toFloat
  let left := v.centreX - 0.5 * v.spanX
  let top := v.centreY + 0.5 * step * rows.toFloat
  let cy := top - (row.toFloat + 0.5) * step
  let mut out := FloatArray.emptyWithCapacity columns
  for column in [0:columns] do
    out := out.push (escape (left + (column.toFloat + 0.5) * step) cy v.maxIter)
  return out

/-- All the rows of sample points, in bands computed by parallel tasks. -/
def sampleRows (v : View) (bands : Nat) : Array FloatArray :=
  let rows := v.height * v.samples
  let perBand := (rows + bands - 1) / bands
  let tasks := (List.range bands).map fun band =>
    Task.spawn fun _ => Id.run do
      let mut out : Array FloatArray := #[]
      for row in [band * perBand : min rows ((band + 1) * perBand)] do
        out := out.push (sampleRow v row)
      return out
  tasks.foldl (fun all task => all ++ task.get) #[]

def bins : Nat := 4096

/-- Where an escape count falls among the bins: counts are spread by their
logarithm, since most of the picture escapes early. -/
def binPosition (maxIter : Nat) (count : Float) : Float :=
  let scaled :=
    Float.log (1.0 + count) / Float.log (2.0 + maxIter.toFloat) * bins.toFloat
  min (max scaled 0.0) (bins.toFloat - 0.001)

/-- For each bin, the number of escaping samples in the bins before it. -/
def cumulative (v : View) (rows : Array FloatArray) : Array Nat × Nat :=
  Id.run do
    let mut histogram := Array.replicate bins 0
    for row in rows do
      for count in row do
        if count >= 0.0 then
          let bin := (binPosition v.maxIter count).toUSize.toNat
          histogram := histogram.modify bin (· + 1)
    let mut before := Array.emptyWithCapacity (bins + 1)
    let mut total := 0
    for n in histogram do
      before := before.push total
      total := total + n
    return (before.push total, total)

/-- The fraction of the escaping samples that escape sooner than this one:
colouring by it gives every colour the same share of the picture. -/
def rank (v : View) (before : Array Nat) (total : Nat) (count : Float) :
    Float :=
  let position := binPosition v.maxIter count
  let bin := position.toUSize.toNat
  let within := position - bin.toFloat
  let low := (before[bin]!).toFloat
  let high := (before[bin + 1]!).toFloat
  (low + within * (high - low)) / (max total 1).toFloat

/-- The control points of the gradient, which is cyclic: indigo, violet,
blue, sea green, a pale mint and a deep green. -/
def gradient : Array (Float × Float × Float × Float) :=
  #[(0.0, 18.0, 8.0, 58.0), (0.2, 112.0, 48.0, 190.0),
    (0.4, 52.0, 108.0, 232.0), (0.58, 38.0, 198.0, 168.0),
    (0.75, 214.0, 250.0, 222.0), (0.88, 18.0, 104.0, 72.0),
    (1.0, 18.0, 8.0, 58.0)]

/-- The colour at a position around the gradient, eased between its control
points so that it has no visible corners. -/
def colour (position : Float) : Float × Float × Float := Id.run do
  let p := position - position.floor
  for i in [0 : gradient.size - 1] do
    let (p0, r0, g0, b0) := gradient[i]!
    let (p1, r1, g1, b1) := gradient[i + 1]!
    if p <= p1 then
      let t := (p - p0) / (p1 - p0)
      let s := t * t * (3.0 - 2.0 * t)
      return (r0 + s * (r1 - r0), g0 + s * (g1 - g0), b0 + s * (b1 - b0))
  return (0.0, 0.0, 0.0)

/-- The colour of a sample: black inside the set; outside, the gradient is
gone round `cycles` times from the earliest escape to the latest. -/
def sampleColour (v : View) (before : Array Nat) (total : Nat)
    (cycles : Float) (count : Float) : Float × Float × Float :=
  if count < 0.0 then (0.0, 0.0, 0.0)
  else colour (cycles * rank v before total count)

def toByte (x : Float) : UInt8 := (min (max x 0.0) 255.0).round.toUInt8

/-- One row of pixels, each the average of its samples. -/
def pixelRow (v : View) (rows : Array FloatArray) (before : Array Nat)
    (total : Nat) (cycles : Float) (y : Nat) : ByteArray := Id.run do
  let n := v.samples
  let scale := 1.0 / (n * n).toFloat
  let mut out := ByteArray.emptyWithCapacity (3 * v.width)
  for x in [0:v.width] do
    let mut r := 0.0
    let mut g := 0.0
    let mut b := 0.0
    for dy in [0:n] do
      let row := rows[y * n + dy]!
      for dx in [0:n] do
        let (r', g', b') :=
          sampleColour v before total cycles row[x * n + dx]!
        r := r + r'
        g := g + g'
        b := b + b'
    out := ((out.push (toByte (r * scale))).push (toByte (g * scale))).push
      (toByte (b * scale))
  return out

/-- The picture, as `3 * width * height` bytes. The samples are computed by
`bands` tasks, the histogram is taken over all of them, and the rows of
pixels are then coloured by tasks again. -/
def renderView (v : View) (bands : Nat) (cycles : Float) : ByteArray :=
  let rows := sampleRows v bands
  let (before, total) := cumulative v rows
  let tasks := (List.range v.height).map fun y =>
    Task.spawn fun _ => pixelRow v rows before total cycles y
  tasks.foldl (fun all task => all ++ task.get)
    (ByteArray.emptyWithCapacity (3 * v.width * v.height))

/-- The classic view of the whole set. -/
def render (width height maxIter samples bands : Nat) : ByteArray :=
  renderView
    { width, height, maxIter, samples, centreX := -0.75, centreY := 0.0,
      spanX := 3.6 } bands 1.75

end Mandel

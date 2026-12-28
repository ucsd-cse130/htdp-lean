import Htdp.Data.Image

/-!
  # `Htdp.Shape`

  Primitive shape constructors ported from Racket's `2htdp/image` and
  Haskell's `Htdp.Shape`:
  `emptyImage`, `circle`, `ellipse`, `square`, `rectangle`, `triangle`,
  `rightTriangle`, `isoscelesTriangle`, `rhombus`, `regularPolygon`,
  `star`, `starPolygon`, `polygon`, `line`, `addLine`, `text`, `emptyScene`.
-/

namespace Htdp

def solid   : Mode := .solid
def outline : Mode := .outline

/-- The empty image (width 0, height 0), identity for `overlay`, `beside`, and `above`. -/
def emptyImage : Image := .empty

/-- Circle of radius `r`. -/
def circle (r : Float) (mode : Mode) (color : Color) : Image :=
  .prim (2.0 * r) (2.0 * r) (.circle r mode color)

/-- Ellipse of total width `w` and total height `h`. -/
def ellipse (w h : Float) (mode : Mode) (color : Color) : Image :=
  .prim w h (.ellipse (w / 2.0) (h / 2.0) mode color)

/-- Square with side length `size`. -/
def square (size : Float) (mode : Mode) (color : Color) : Image :=
  .prim size size (.rect size size mode color)

/-- Rectangle with width `w` and height `h`. -/
def rectangle (w h : Float) (mode : Mode) (color : Color) : Image :=
  .prim w h (.rect w h mode color)

/-- Line segment from `(0, 0)` to `(x, y)` (screen coordinates: `+x` right, `+y` down). -/
def line (x y : Float) (color : Color) : Image :=
  let w := Float.abs x
  let h := Float.abs y
  let cx := x / 2.0
  let cy := y / 2.0
  .prim w h (.line (-cx) (-cy) (x - cx) (y - cy) color)

/-- Draw a line from `(x0, y0)` to `(x1, y1)` on top of `image`
    (origin at the top-left corner of `image`). -/
def addLine (image : Image) (x0 y0 x1 y1 : Float) (color : Color) : Image :=
  let iw := width image
  let ih := height image
  let minX := min 0.0 (min x0 x1)
  let maxX := max iw (max x0 x1)
  let minY := min 0.0 (min y0 y1)
  let maxY := max ih (max y0 y1)
  let w := maxX - minX
  let h := maxY - minY
  let cx := (minX + maxX) / 2.0
  let cy := (minY + maxY) / 2.0
  let lcx := (x0 + x1) / 2.0
  let lcy := (y0 + y1) / 2.0
  let lineImg := .prim (Float.abs (x1 - x0)) (Float.abs (y1 - y0))
    (.line (x0 - lcx) (y0 - lcy) (x1 - lcx) (y1 - lcy) color)
  .compose w h (lcx - cx) (lcy - cy) lineImg (iw / 2.0 - cx) (ih / 2.0 - cy) image

/-- Construct an `Image` from an arbitrary list of 2D vertices (in screen coordinates),
    automatically centering the polygon inside its exact bounding box. -/
def polygon (pts : List (Float × Float)) (mode : Mode) (color : Color) : Image :=
  match pts with
  | [] => .empty
  | (x0, y0) :: rest =>
    let (minX, maxX, minY, maxY) :=
      rest.foldl (init := (x0, x0, y0, y0)) fun (mnX, mxX, mnY, mxY) (x, y) =>
        (min mnX x, max mxX x, min mnY y, max mxY y)
    let w := maxX - minX
    let h := maxY - minY
    let cx := (minX + maxX) / 2.0
    let cy := (minY + maxY) / 2.0
    let centered := pts.map fun (x, y) => (x - cx, y - cy)
    .prim w h (.polygon centered mode color)

private def sqrt3 : Float := Float.sqrt 3.0

private def degToRad (d : Float) : Float :=
  d * pi / 180.0

/-- Upward-pointing equilateral triangle with side length `sideLength`. -/
def triangle (sideLength : Float) (mode : Mode) (color : Color) : Image :=
  let h := sideLength * sqrt3 / 2.0
  let pts := [ (0.0, -h / 2.0)
             , (-sideLength / 2.0, h / 2.0)
             , (sideLength / 2.0, h / 2.0)
             ]
  .prim sideLength h (.polygon pts mode color)

/-- Right triangle with legs of width `w` (bottom) and height `h` (left),
    right angle at the bottom-left corner. -/
def rightTriangle (w h : Float) (mode : Mode) (color : Color) : Image :=
  let pts := [ (-w / 2.0, -h / 2.0)
             , (-w / 2.0,  h / 2.0)
             , ( w / 2.0,  h / 2.0)
             ]
  .prim w h (.polygon pts mode color)

/-- Upward-pointing isosceles triangle with two equal sides of length `sideLength`
    meeting at apex angle `angleDeg` (in degrees). -/
def isoscelesTriangle (sideLength angleDeg : Float) (mode : Mode) (color : Color) : Image :=
  let halfRad := degToRad (angleDeg / 2.0)
  let halfBase := sideLength * Float.sin halfRad
  let h := sideLength * Float.cos halfRad
  let pts := [ (0.0, -h / 2.0)
             , (-halfBase, h / 2.0)
             , ( halfBase, h / 2.0)
             ]
  .prim (2.0 * halfBase) h (.polygon pts mode color)

/-- Rhombus with side length `sideLength` and top/bottom interior angle `angleDeg` (in degrees). -/
def rhombus (sideLength angleDeg : Float) (mode : Mode) (color : Color) : Image :=
  let halfRad := degToRad (angleDeg / 2.0)
  let vr := sideLength * Float.cos halfRad
  let hr := sideLength * Float.sin halfRad
  let pts := [(0.0, -vr), (hr, 0.0), (0.0, vr), (-hr, 0.0)]
  .prim (2.0 * hr) (2.0 * vr) (.polygon pts mode color)

/-- Regular convex polygon with `sides` edges (for `sides ≥ 3`), each of length `sideLength`,
    resting on a horizontal bottom edge. -/
def regularPolygon (sideLength : Float) (sides : Nat) (mode : Mode) (color : Color) : Image :=
  if sides < 3 then .empty
  else
    let n := Float.ofNat sides
    let r := sideLength / (2.0 * Float.sin (pi / n))
    -- Start so the bottom edge is horizontal: bottom-right vertex at `pi/2 - pi/n`
    let startAngle := pi / 2.0 - pi / n
    let step := 2.0 * pi / n
    let pts := (List.range sides).map fun i =>
      let θ := startAngle + Float.ofNat i * step
      (r * Float.cos θ, r * Float.sin θ)
    polygon pts mode color

/-- General star polygon `{pointCount / stepCount}` with `pointCount` outer points
    and edge length `sideLength` (e.g. `starPolygon 40 5 2` is a classic 5-pointed star;
    `starPolygon 40 8 3` is an 8-pointed octagram). -/
def starPolygon (sideLength : Float) (pointCount stepCount : Nat) (mode : Mode) (color : Color) : Image :=
  if pointCount < 3 || stepCount == 0 || 2 * stepCount >= pointCount then .empty
  else
    let n := Float.ofNat pointCount
    let k := Float.ofNat stepCount
    -- Outer circumradius `rOut` from chord length `sideLength` spanning `k` steps
    let rOut := sideLength / (2.0 * Float.sin (k * pi / n))
    -- Inner radius where adjacent star chords intersect
    let rIn := rOut * Float.cos (k * pi / n) / Float.cos ((k - 1.0) * pi / n)
    let startAngle := -pi / 2.0
    let step := pi / n
    let pts := (List.range (2 * pointCount)).map fun i =>
      let r := if i % 2 == 0 then rOut else rIn
      let θ := startAngle + Float.ofNat i * step
      (r * Float.cos θ, r * Float.sin θ)
    polygon pts mode color

/-- Classic 5-pointed star with side length `sideLength` (distance between adjacent star points). -/
def star (sideLength : Float) (mode : Mode) (color : Color) : Image :=
  starPolygon sideLength 5 2 mode color

/-- Render a text label at `fontSize` (in pixels) in `color`. -/
def text (content : String) (fontSize : Float) (color : Color) : Image :=
  let w := max (fontSize * 0.5) (Float.ofNat content.length * fontSize * 0.6)
  let h := fontSize * 1.2
  .prim w h (.text content fontSize color)

/-- Create a white rectangular scene of size `w × h` with a thin black outline
    (matching Racket's `empty-scene`). -/
def emptyScene (w h : Float) : Image :=
  frame (rectangle w h solid white)

end Htdp

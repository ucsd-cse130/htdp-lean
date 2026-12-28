/-!
  # `Htdp.Data.Image`

  Core data types for `htdp-lean`, a zero-dependency Lean 4 port of Racket's
  `2htdp/image` and Haskell's `htdp-image` libraries.

  Provides:
  - `Color`, RGBA constructors, blending, adjustment helpers, and named CSS colors
  - `Mode` (`solid`, `outline`)
  - `Prim` and `Image` (algebraic image tree with O(1) cached bounding boxes)
  - Dimensions (`width`, `height`) and geometric transforms (`rotate`, `scale`,
    `scaleXY`, `flipHorizontal`, `flipVertical`, `frame`)
  - Flattening (`flatten`) for inspection and testing
-/

namespace Htdp

/-! ## Colors -/

/-- RGBA color with channel values in `[0.0, 1.0]`. -/
structure Color where
  r : Float
  g : Float
  b : Float
  a : Float := 1.0
  deriving Repr, BEq, Inhabited

private def clamp01 (x : Float) : Float :=
  if x < 0.0 then 0.0 else if x > 1.0 then 1.0 else x

/-- Construct a `Color` from floating-point RGBA channels in `[0.0, 1.0]`. -/
def makeColor (r g b alpha : Float) : Color :=
  { r := clamp01 r, g := clamp01 g, b := clamp01 b, a := clamp01 alpha }

/-- Construct a `Color` from integer RGBA channels in `[0, 255]`. -/
def makeColorI (r g b a : Int) : Color :=
  makeColor
    (Float.ofInt r / 255.0)
    (Float.ofInt g / 255.0)
    (Float.ofInt b / 255.0)
    (Float.ofInt a / 255.0)

/-- Extract the `(r, g, b, a)` channels of a `Color` in `[0.0, 1.0]`. -/
def rgbaOfColor (c : Color) : Float × Float × Float × Float :=
  (c.r, c.g, c.b, c.a)

/-- Weighted linear blend of two colors in proportion `p1 : p2`. -/
def mixColors (p1 p2 : Float) (c1 c2 : Color) : Color :=
  let total := p1 + p2
  if total == 0.0 then c1
  else
    let w1 := p1 / total
    let w2 := p2 / total
    { r := clamp01 (w1 * c1.r + w2 * c2.r)
    , g := clamp01 (w1 * c1.g + w2 * c2.g)
    , b := clamp01 (w1 * c1.b + w2 * c2.b)
    , a := clamp01 (w1 * c1.a + w2 * c2.a)
    }

/-- Porter-Duff source-over color compositing (`c1` over `c2`). -/
def addColors (c1 c2 : Color) : Color :=
  let outA := c1.a + c2.a * (1.0 - c1.a)
  if outA == 0.0 then { r := 0.0, g := 0.0, b := 0.0, a := 0.0 }
  else
    { r := clamp01 ((c1.r * c1.a + c2.r * c2.a * (1.0 - c1.a)) / outA)
    , g := clamp01 ((c1.g * c1.a + c2.g * c2.a * (1.0 - c1.a)) / outA)
    , b := clamp01 ((c1.b * c1.a + c2.b * c2.a * (1.0 - c1.a)) / outA)
    , a := clamp01 outA
    }

def withRed   (r : Float) (c : Color) : Color := { c with r := clamp01 r }
def withGreen (g : Float) (c : Color) : Color := { c with g := clamp01 g }
def withBlue  (b : Float) (c : Color) : Color := { c with b := clamp01 b }
def withAlpha (a : Float) (c : Color) : Color := { c with a := clamp01 a }

/-- Grayscale color with brightness `v ∈ [0.0, 1.0]`. -/
def greyN (v : Float) : Color :=
  let x := clamp01 v
  { r := x, g := x, b := x, a := 1.0 }

/-- Slightly darken a color (scales RGB by 0.75). -/
def dim (c : Color) : Color :=
  { c with r := c.r * 0.75, g := c.g * 0.75, b := c.b * 0.75 }

/-- Slightly brighten a color (scales RGB by 1.25, clamped to 1.0). -/
def bright (c : Color) : Color :=
  { c with r := clamp01 (c.r * 1.25), g := clamp01 (c.g * 1.25), b := clamp01 (c.b * 1.25) }

/-- Mix a color 30% toward white. -/
def light (c : Color) : Color :=
  mixColors 0.7 0.3 c { r := 1.0, g := 1.0, b := 1.0, a := c.a }

/-- Mix a color 30% toward black. -/
def dark (c : Color) : Color :=
  mixColors 0.7 0.3 c { r := 0.0, g := 0.0, b := 0.0, a := c.a }

-- Standard CSS / `Data.Colour.Names` colors
def transparent : Color := makeColorI 0   0   0   0
def black       : Color := makeColorI 0   0   0   255
def white       : Color := makeColorI 255 255 255 255
def red         : Color := makeColorI 255 0   0   255
def green       : Color := makeColorI 0   128 0   255
def blue        : Color := makeColorI 0   0   255 255
def yellow      : Color := makeColorI 255 255 0   255
def cyan        : Color := makeColorI 0   255 255 255
def magenta     : Color := makeColorI 255 0   255 255
def violet      : Color := makeColorI 238 130 238 255
def azure       : Color := makeColorI 240 255 255 255
def aquamarine  : Color := makeColorI 127 255 212 255
def chartreuse  : Color := makeColorI 127 255 0   255
def orange      : Color := makeColorI 255 165 0   255
def gray        : Color := makeColorI 128 128 128 255
def grey        : Color := gray
def silver      : Color := makeColorI 192 192 192 255
def purple      : Color := makeColorI 128 0   128 255
def indigo      : Color := makeColorI 75  0   130 255
def pink        : Color := makeColorI 255 192 203 255
def brown       : Color := makeColorI 165 42  42  255
def gold        : Color := makeColorI 255 215 0   255
def navy        : Color := makeColorI 0   0   128 255
def teal        : Color := makeColorI 0   128 128 255
def coral       : Color := makeColorI 255 127 80  255
def crimson     : Color := makeColorI 220 20  60  255
def lime        : Color := makeColorI 0   255 0   255

private def clampByte (x : Float) : Nat :=
  let v := (x * 255.0 + 0.5).floor
  if v <= 0.0 then 0
  else if v >= 255.0 then 255
  else v.toUInt64.toNat

/-- Format a color's RGB channels as an SVG `rgb(r,g,b)` string. -/
def Color.toSvgRgb (c : Color) : String :=
  s!"rgb({clampByte c.r},{clampByte c.g},{clampByte c.b})"

/-! ## Modes and Primitives -/

/-- Fill/stroke drawing mode for shapes. -/
inductive Mode where
  | solid
  | outline
  deriving Repr, BEq, DecidableEq, Inhabited

/-- A primitive shape centered at `(0, 0)` in screen coordinates (`+x` right, `+y` down). -/
inductive Prim where
  | circle  (r : Float) (mode : Mode) (color : Color)
  | ellipse (rx ry : Float) (mode : Mode) (color : Color)
  | rect    (w h : Float) (mode : Mode) (color : Color)
  | polygon (pts : List (Float × Float)) (mode : Mode) (color : Color)
  | line    (x0 y0 x1 y1 : Float) (color : Color)
  | text    (content : String) (fontSize : Float) (color : Color)
  deriving Repr, BEq, Inhabited

/-! ## Images & Transforms -/

/-- An `Image` is an algebraic tree of primitives and geometric combinators
    with an `O(1)` cached bounding box `(w, h)` centered at `(0, 0)`. -/
inductive Image where
  | empty
  | prim    (w h : Float) (p : Prim)
  /-- Draw `bot` first (underneath) shifted by `(dxBot, dyBot)`, then `top`
      on top shifted by `(dxTop, dyTop)`. Combined bounding box is `(w, h)`. -/
  | compose (w h : Float)
      (dxTop dyTop : Float) (top : Image)
      (dxBot dyBot : Float) (bot : Image)
  /-- Counter-clockwise rotation by `deg` degrees around the image center. -/
  | rotated (w h : Float) (deg : Float) (img : Image)
  /-- Scale by `(sx, sy)` around the image center (negative values mirror). -/
  | scaled  (w h : Float) (sx sy : Float) (img : Image)
  /-- Clip `img` (shifted by `(dx, dy)`) to the centered rectangle `[-w/2, w/2] × [-h/2, h/2]`. -/
  | clipped (w h : Float) (dx dy : Float) (img : Image)
  deriving Repr, BEq

instance : Inhabited Image := ⟨.empty⟩

def Image.isEmpty : Image → Bool
  | .empty => true
  | _      => false

/-- Total width of an `Image`. -/
def width : Image → Float
  | .empty                   => 0.0
  | .prim w _ _              => w
  | .compose w _ _ _ _ _ _ _ => w
  | .rotated w _ _ _         => w
  | .scaled w _ _ _ _        => w
  | .clipped w _ _ _ _       => w

/-- Total height of an `Image`. -/
def height : Image → Float
  | .empty                   => 0.0
  | .prim _ h _              => h
  | .compose _ h _ _ _ _ _ _ => h
  | .rotated _ h _ _         => h
  | .scaled _ h _ _ _        => h
  | .clipped _ h _ _ _       => h

def pi : Float := 3.14159265358979323846

/-- Rotate `img` counter-clockwise by `degCounterClockwise` degrees. -/
def rotate (degCounterClockwise : Float) (img : Image) : Image :=
  match img with
  | .empty => .empty
  | _ =>
    let rad := degCounterClockwise * pi / 180.0
    let c := Float.abs (Float.cos rad)
    let s := Float.abs (Float.sin rad)
    let w := width img
    let h := height img
    .rotated (w * c + h * s) (w * s + h * c) degCounterClockwise img

/-- Scale `img` independently along the X and Y axes. Negative factors flip the image. -/
def scaleXY (sx sy : Float) (img : Image) : Image :=
  match img with
  | .empty => .empty
  | _ =>
    .scaled (Float.abs sx * width img) (Float.abs sy * height img) sx sy img

/-- Uniformly scale `img` by factor `k`. -/
def scale (k : Float) (img : Image) : Image :=
  scaleXY k k img

/-- Mirror `img` left-to-right. -/
def flipHorizontal (img : Image) : Image :=
  scaleXY (-1.0) 1.0 img

/-- Mirror `img` top-to-bottom. -/
def flipVertical (img : Image) : Image :=
  scaleXY 1.0 (-1.0) img

/-- Draw a thin black bounding-box frame around `img`. -/
def frame (img : Image) : Image :=
  match img with
  | .empty => .empty
  | _ =>
    let w := width img
    let h := height img
    let border := .prim w h (.rect w h .outline black)
    .compose w h 0.0 0.0 border 0.0 0.0 img

/-! ## Flattening (for Inspection & Testing) -/

/-- A primitive placed at center `(cx, cy)` in canvas coordinates `[0, width] × [0, height]`
    with accumulated counter-clockwise rotation `rotDeg` and scale `(sx, sy)`. -/
structure PlacedPrim where
  cx     : Float
  cy     : Float
  rotDeg : Float := 0.0
  sx     : Float := 1.0
  sy     : Float := 1.0
  prim   : Prim
  deriving Repr, BEq, Inhabited

private def flattenAux (img : Image) (ox oy : Float) (acc : Array PlacedPrim) : Array PlacedPrim :=
  match img with
  | .empty => acc
  | .prim _ _ p => acc.push { cx := ox, cy := oy, prim := p }
  | .compose _ _ dxTop dyTop top dxBot dyBot bot =>
    let acc := flattenAux bot (ox + dxBot) (oy + dyBot) acc
    flattenAux top (ox + dxTop) (oy + dyTop) acc
  | .rotated _ _ deg inner =>
    let rad := -deg * pi / 180.0
    let cosA := Float.cos rad
    let sinA := Float.sin rad
    let innerPrims := flattenAux inner 0.0 0.0 #[]
    innerPrims.foldl (init := acc) fun a pp =>
      let rx := pp.cx * cosA - pp.cy * sinA
      let ry := pp.cx * sinA + pp.cy * cosA
      a.push { pp with cx := ox + rx, cy := oy + ry, rotDeg := pp.rotDeg + deg }
  | .scaled _ _ sx sy inner =>
    let innerPrims := flattenAux inner 0.0 0.0 #[]
    innerPrims.foldl (init := acc) fun a pp =>
      a.push { pp with cx := ox + pp.cx * sx, cy := oy + pp.cy * sy, sx := pp.sx * sx, sy := pp.sy * sy }
  | .clipped _ _ dx dy inner =>
    flattenAux inner (ox + dx) (oy + dy) acc

/-- Flatten an `Image` into its ordered array of placed primitives in canvas
    coordinates `[0, width] × [0, height]`, ordered back-to-front. -/
def flatten (img : Image) : Array PlacedPrim :=
  flattenAux img (width img / 2.0) (height img / 2.0) #[]

end Htdp

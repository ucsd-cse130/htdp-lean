import Htdp.Data.Image

/-!
  # `Htdp.Combinator`

  Image layout and scene combinators ported from Racket's `2htdp/image` and
  Haskell's `Htdp.Combinator`:
  - `Alignment` (`low`, `mid`, `high`)
  - `overlay`, `overlayAlign`, `overlayOffset`, `overlayAlignOffset`, `overlayXY`
  - `underlay`, `underlayAlign`, `underlayOffset`, `underlayAlignOffset`, `underlayXY`
  - `beside`, `besides`, `besideAlign`, `besidesAlign`
  - `above`, `aboves`, `aboveAlign`, `abovesAlign`
  - `placeImage`, `placeImageAlign`, `placeImages`, `placeImagesAlign`, `crop`
-/

namespace Htdp

/-- Alignment along an axis:
    - horizontally: `low` = left, `mid` = center, `high` = right
    - vertically:   `low` = bottom, `mid` = center, `high` = top -/
inductive Alignment where
  | low
  | mid
  | high
  deriving Repr, BEq, DecidableEq

def low  : Alignment := .low
def mid  : Alignment := .mid
def high : Alignment := .high

private def xAnchor (a : Alignment) (w : Float) : Float :=
  match a with
  | .low  => -w / 2.0   -- left edge
  | .mid  => 0.0        -- center
  | .high => w / 2.0    -- right edge

private def yAnchor (a : Alignment) (h : Float) : Float :=
  match a with
  | .low  => h / 2.0    -- bottom edge (screen coords: +y down)
  | .mid  => 0.0        -- center
  | .high => -h / 2.0   -- top edge

/-! ## Overlay & Underlay -/

/-- Place `i1` directly on top of `i2`, aligned at their centers. -/
def overlay (i1 i2 : Image) : Image :=
  if i1.isEmpty then i2
  else if i2.isEmpty then i1
  else
    let w := max (width i1) (width i2)
    let h := max (height i1) (height i2)
    .compose w h 0.0 0.0 i1 0.0 0.0 i2

/-- Overlay `i1` on top of `i2` aligned by `(xAlign, yAlign)`, shifting `i2`
    by `(x, y)` (screen coordinates: `+x` right, `+y` down), then re-centering. -/
def overlayAlignOffset (xAlign yAlign : Alignment) (i1 : Image) (x y : Float) (i2 : Image) : Image :=
  if i1.isEmpty then i2
  else if i2.isEmpty then i1
  else
    let w1 := width i1; let h1 := height i1
    let w2 := width i2; let h2 := height i2
    let cx1 := -xAnchor xAlign w1
    let cy1 := -yAnchor yAlign h1
    let cx2 := x - xAnchor xAlign w2
    let cy2 := y - yAnchor yAlign h2
    let minX := min (cx1 - w1 / 2.0) (cx2 - w2 / 2.0)
    let maxX := max (cx1 + w1 / 2.0) (cx2 + w2 / 2.0)
    let minY := min (cy1 - h1 / 2.0) (cy2 - h2 / 2.0)
    let maxY := max (cy1 + h1 / 2.0) (cy2 + h2 / 2.0)
    let w := maxX - minX
    let h := maxY - minY
    let midX := (minX + maxX) / 2.0
    let midY := (minY + maxY) / 2.0
    .compose w h (cx1 - midX) (cy1 - midY) i1 (cx2 - midX) (cy2 - midY) i2

/-- Overlay `i1` on top of `i2` aligned by `(xAlign, yAlign)`. -/
def overlayAlign (xAlign yAlign : Alignment) (i1 i2 : Image) : Image :=
  overlayAlignOffset xAlign yAlign i1 0.0 0.0 i2

/-- Overlay `i1` on top of `i2`, shifting `i2`'s center by `(x, y)` relative to `i1`. -/
def overlayOffset (i1 : Image) (x y : Float) (i2 : Image) : Image :=
  overlayAlignOffset mid mid i1 x y i2

/-- Overlay `i1` on top of `i2`, shifting `i2`'s top-left corner by `(x, y)` relative to `i1`. -/
def overlayXY (i1 : Image) (x y : Float) (i2 : Image) : Image :=
  overlayAlignOffset low high i1 x y i2

/-- Place `i1` underneath `i2`, aligned at their centers. -/
def underlay (i1 i2 : Image) : Image :=
  overlay i2 i1

def underlayAlign (xAlign yAlign : Alignment) (i1 i2 : Image) : Image :=
  overlayAlign xAlign yAlign i2 i1

def underlayOffset (i1 : Image) (x y : Float) (i2 : Image) : Image :=
  overlayOffset i2 (-x) (-y) i1

def underlayAlignOffset (xAlign yAlign : Alignment) (i1 : Image) (x y : Float) (i2 : Image) : Image :=
  overlayAlignOffset xAlign yAlign i2 (-x) (-y) i1

def underlayXY (i1 : Image) (x y : Float) (i2 : Image) : Image :=
  underlayAlignOffset low high i1 x y i2

/-! ## Beside & Above -/

/-- Place `i1` to the left of `i2`, aligned vertically according to `yAlign`. -/
def besideAlign (yAlign : Alignment) (i1 i2 : Image) : Image :=
  if i1.isEmpty then i2
  else if i2.isEmpty then i1
  else
    let w1 := width i1; let h1 := height i1
    let w2 := width i2; let h2 := height i2
    let w := w1 + w2
    let h := max h1 h2
    let dx1 := -w2 / 2.0
    let dx2 :=  w1 / 2.0
    let dy (hi : Float) : Float :=
      match yAlign with
      | .high => -h / 2.0 + hi / 2.0
      | .mid  => 0.0
      | .low  =>  h / 2.0 - hi / 2.0
    .compose w h dx1 (dy h1) i1 dx2 (dy h2) i2

/-- Place `i1` to the left of `i2`, vertically centered. -/
def beside (i1 i2 : Image) : Image :=
  besideAlign mid i1 i2

/-- Place a list of images side by side, aligned vertically according to `yAlign`. -/
def besidesAlign (yAlign : Alignment) : List Image → Image
  | []      => .empty
  | [i]     => i
  | i :: is => besideAlign yAlign i (besidesAlign yAlign is)

/-- Place a list of images side by side, vertically centered. -/
def besides (is : List Image) : Image :=
  besidesAlign mid is

/-- Place `i1` above `i2`, aligned horizontally according to `xAlign`. -/
def aboveAlign (xAlign : Alignment) (i1 i2 : Image) : Image :=
  if i1.isEmpty then i2
  else if i2.isEmpty then i1
  else
    let w1 := width i1; let h1 := height i1
    let w2 := width i2; let h2 := height i2
    let w := max w1 w2
    let h := h1 + h2
    let dy1 := -h2 / 2.0
    let dy2 :=  h1 / 2.0
    let dx (wi : Float) : Float :=
      match xAlign with
      | .low  => -w / 2.0 + wi / 2.0
      | .mid  => 0.0
      | .high =>  w / 2.0 - wi / 2.0
    .compose w h (dx w1) dy1 i1 (dx w2) dy2 i2

/-- Place `i1` above `i2`, horizontally centered. -/
def above (i1 i2 : Image) : Image :=
  aboveAlign mid i1 i2

/-- Stack a list of images vertically, aligned horizontally according to `xAlign`. -/
def abovesAlign (xAlign : Alignment) : List Image → Image
  | []      => .empty
  | [i]     => i
  | i :: is => aboveAlign xAlign i (abovesAlign xAlign is)

/-- Stack a list of images vertically, horizontally centered. -/
def aboves (is : List Image) : Image :=
  abovesAlign mid is

/-! ## Scenes & Cropping -/

/-- Crop `img` to the rectangle `[x, x + w] × [y, y + h]` measured from the
    top-left corner of `img`. -/
def crop (x y w h : Float) (img : Image) : Image :=
  if img.isEmpty || w <= 0.0 || h <= 0.0 then .empty
  else
    let dx := width img / 2.0 - (x + w / 2.0)
    let dy := height img / 2.0 - (y + h / 2.0)
    .clipped w h dx dy img

/-- Place `img` onto `scene` with `img`'s `(xAlign, yAlign)` anchor at `(x, y)`
    from the top-left of `scene`, cropping the result to `scene`'s bounding box. -/
def placeImageAlign (img : Image) (x y : Float) (xAlign yAlign : Alignment) (scene : Image) : Image :=
  if scene.isEmpty then .empty
  else if img.isEmpty then scene
  else
    let sw := width scene; let sh := height scene
    let iw := width img;   let ih := height img
    let dxImg := -sw / 2.0 + x - xAnchor xAlign iw
    let dyImg := -sh / 2.0 + y - yAnchor yAlign ih
    .clipped sw sh 0.0 0.0 (.compose sw sh dxImg dyImg img 0.0 0.0 scene)

/-- Place `img` centered at `(x, y)` from the top-left of `scene`, cropping to `scene`. -/
def placeImage (img : Image) (x y : Float) (scene : Image) : Image :=
  placeImageAlign img x y mid mid scene

/-- Place multiple `(image, (x, y))` pairs onto `scene` using `(xAlign, yAlign)`. -/
def placeImagesAlign (items : List (Image × Float × Float)) (xAlign yAlign : Alignment) (scene : Image) : Image :=
  items.foldl (init := scene) fun acc (img, x, y) =>
    placeImageAlign img x y xAlign yAlign acc

/-- Place multiple `(image, (x, y))` pairs centered onto `scene`. -/
def placeImages (items : List (Image × Float × Float)) (scene : Image) : Image :=
  placeImagesAlign items mid mid scene

end Htdp

import Htdp

/-!
  # `HtdpTests`

  Unit test suite (`#guard`) covering colors, shapes, combinators,
  transforms, scenes/cropping, and SVG rendering.
-/

open Htdp

namespace HtdpTests

private def approxEq (a b : Float) : Bool :=
  Float.abs (a - b) < 1e-2

/-! ## Colors -/

#guard red.toSvgRgb == "rgb(255,0,0)"
#guard green.toSvgRgb == "rgb(0,128,0)"
#guard blue.toSvgRgb == "rgb(0,0,255)"
#guard violet.toSvgRgb == "rgb(238,130,238)"
#guard (greyN 0.5).toSvgRgb == "rgb(128,128,128)"
#guard (mixColors 1.0 1.0 black white).toSvgRgb == "rgb(128,128,128)"
#guard approxEq (withAlpha 0.5 red).a 0.5
#guard approxEq (rgbaOfColor (makeColor 0.2 0.4 0.6 0.8)).1 0.2
#guard approxEq (dim white).r 0.75
#guard approxEq (bright (greyN 0.5)).r 0.625

/-! ## Shapes & Dimensions -/

#guard emptyImage.isEmpty == true
#guard approxEq (width emptyImage) 0.0
#guard approxEq (height emptyImage) 0.0

#guard approxEq (width (circle 25 solid red)) 50.0
#guard approxEq (height (circle 25 solid red)) 50.0

#guard approxEq (width (ellipse 60 30 solid blue)) 60.0
#guard approxEq (height (ellipse 60 30 solid blue)) 30.0

#guard approxEq (width (square 40 solid green)) 40.0
#guard approxEq (height (square 40 solid green)) 40.0

#guard approxEq (width (rectangle 80 20 outline black)) 80.0
#guard approxEq (height (rectangle 80 20 outline black)) 20.0

#guard approxEq (width (triangle 100 solid blue)) 100.0
#guard approxEq (height (triangle 100 solid blue)) (100.0 * Float.sqrt 3.0 / 2.0)

#guard approxEq (width (rightTriangle 30 40 solid orange)) 30.0
#guard approxEq (height (rightTriangle 30 40 solid orange)) 40.0

-- Equilateral isosceles triangle (60° apex) matches `triangle`
#guard approxEq (width (isoscelesTriangle 100 60 solid red)) 100.0
#guard approxEq (height (isoscelesTriangle 100 60 solid red)) (100.0 * Float.sqrt 3.0 / 2.0)

-- Regular 4-gon of side 50 has width 50 and height 50
#guard approxEq (width (regularPolygon 50 4 solid purple)) 50.0
#guard approxEq (height (regularPolygon 50 4 solid purple)) 50.0
#guard (regularPolygon 50 2 solid purple).isEmpty == true

-- 5-pointed star of side length 60 has horizontal chord width 60.0
#guard approxEq (width (star 60 solid gold)) 60.0
#guard (height (star 60 solid gold)) > 55.0
#guard (starPolygon 60 5 3 solid gold).isEmpty == true

-- Rhombus with 90° angle is a rotated square of side s (diagonal s * sqrt 2)
#guard approxEq (width (rhombus 50 90 solid cyan)) (50.0 * Float.sqrt 2.0)
#guard approxEq (height (rhombus 50 90 solid cyan)) (50.0 * Float.sqrt 2.0)

-- Empty scene
#guard approxEq (width (emptyScene 200 150)) 200.0
#guard approxEq (height (emptyScene 200 150)) 150.0

/-! ## Combinators -/

-- Identity with `emptyImage`
#guard overlay emptyImage (square 10 solid red) == square 10 solid red
#guard overlay (square 10 solid red) emptyImage == square 10 solid red
#guard beside emptyImage (square 10 solid red) == square 10 solid red
#guard above (square 10 solid red) emptyImage == square 10 solid red
#guard (besides []).isEmpty == true
#guard (aboves []).isEmpty == true

-- `beside` / `besides`
#guard approxEq (width (beside (square 20 solid red) (square 30 solid blue))) 50.0
#guard approxEq (height (beside (square 20 solid red) (square 30 solid blue))) 30.0
#guard approxEq (width (besides [square 10 solid red, square 20 solid green, square 30 solid blue])) 60.0

-- `above` / `aboves`
#guard approxEq (width (above (square 20 solid red) (square 30 solid blue))) 30.0
#guard approxEq (height (above (square 20 solid red) (square 30 solid blue))) 50.0
#guard approxEq (height (aboves [square 10 solid red, square 20 solid green, square 30 solid blue])) 60.0

-- `overlay` / `underlay` draw order (back to front)
#guard (flatten (overlay (circle 10 solid red) (circle 20 solid blue))).size == 2
#guard match (flatten (overlay (circle 10 solid red) (circle 20 solid blue)))[0]!.prim with
       | .circle r _ _ => approxEq r 20.0
       | _ => false
#guard match (flatten (underlay (circle 10 solid red) (circle 20 solid blue)))[0]!.prim with
       | .circle r _ _ => approxEq r 10.0
       | _ => false

-- `overlayOffset` expands bounding box properly
#guard approxEq (width (overlayOffset (square 20 solid red) 10 0 (square 20 solid blue))) 30.0
#guard approxEq (height (overlayOffset (square 20 solid red) 0 15 (square 20 solid blue))) 35.0

-- `besideAlign` aligns tops (`high`) and bottoms (`low`)
#guard let ps := flatten (besideAlign high (square 10 solid red) (square 30 solid blue))
       approxEq ps[1]!.cy 5.0 && approxEq ps[0]!.cy 15.0
#guard let ps := flatten (besideAlign low (square 10 solid red) (square 30 solid blue))
       approxEq ps[1]!.cy 25.0 && approxEq ps[0]!.cy 15.0

/-! ## Transforms, Scenes, and Cropping -/

-- `rotate` 90° swaps width and height of a rectangle
#guard approxEq (width (rotate 90 (rectangle 60 20 solid red))) 20.0
#guard approxEq (height (rotate 90 (rectangle 60 20 solid red))) 60.0

-- `scale`, `scaleXY`, `flipHorizontal`, `flipVertical`
#guard approxEq (width (scale 2.5 (square 20 solid red))) 50.0
#guard approxEq (width (scaleXY 3.0 0.5 (rectangle 20 40 solid red))) 60.0
#guard approxEq (height (scaleXY 3.0 0.5 (rectangle 20 40 solid red))) 20.0
#guard approxEq (width (flipHorizontal (rightTriangle 30 40 solid red))) 30.0
#guard approxEq (height (flipVertical (rightTriangle 30 40 solid red))) 40.0

-- `placeImage` preserves scene bounding box even when child extends past edge
#guard approxEq (width (placeImage (circle 40 solid red) 10 10 (emptyScene 100 80))) 100.0
#guard approxEq (height (placeImage (circle 40 solid red) 10 10 (emptyScene 100 80))) 80.0

-- `crop`
#guard approxEq (width (crop 10 10 40 30 (square 100 solid blue))) 40.0
#guard approxEq (height (crop 10 10 40 30 (square 100 solid blue))) 30.0

/-! ## SVG Rendering & XML Escaping -/

private def hasSubstr (s sub : String) : Bool :=
  (s.splitOn sub).length > 1

#guard (toSvg (circle 50 solid red)).startsWith "<svg "
#guard hasSubstr (toSvg (text "a < b & c > d" 16 black)) "&lt;"
#guard hasSubstr (toSvg (text "a < b & c > d" 16 black)) "&amp;"
#guard hasSubstr (toSvg (text "a < b & c > d" 16 black)) "&gt;"
#guard hasSubstr (toSvg (crop 0 0 20 20 (circle 30 solid blue))) "<clipPath "

end HtdpTests

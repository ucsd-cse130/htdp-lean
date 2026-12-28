import Htdp

/-!
  # `Examples`

  Generates a gallery of showcase SVG images in `examples/`.
  Run with `lake exe htdp-examples`.
-/

open Htdp

private def rainbowExample : Image :=
  let rings := [ (140.0, red), (120.0, orange), (100.0, yellow)
               , (80.0, green), (60.0, cyan), (40.0, blue), (20.0, violet) ]
  rings.foldl (init := emptyImage) fun acc (r, col) =>
    overlay (circle r solid col) acc

private def shapesGallery : Image :=
  let gap := rectangle 16 1 solid transparent
  let items :=
    [ circle 35 solid coral
    , triangle 70 solid teal
    , regularPolygon 42 5 solid purple
    , regularPolygon 38 6 solid orange
    , star 65 solid gold
    , starPolygon 55 8 3 solid crimson
    , rhombus 45 60 solid blue
    ]
  let row := besides (items.intersperse gap)
  let pad := rectangle 1 16 solid transparent
  aboves [pad, beside gap (beside row gap), pad]

private def sierpinski (n : Nat) (base : Image) : Image :=
  match n with
  | 0     => base
  | n + 1 =>
    let t := sierpinski n base
    above t (beside t t)

private def sceneExample : Image :=
  let sky    := rectangle 320 140 solid (makeColorI 135 206 235 255)
  let grass  := rectangle 320 60 solid (makeColorI 60 179 113 255)
  let bg     := frame (above sky grass)
  let sun    := overlay (circle 22 solid gold) (star 58 solid (withAlpha 0.6 yellow))
  let roof   := triangle 90 solid crimson
  let walls  := overlayAlign mid low (rectangle 20 34 solid brown) (square 68 solid (makeColorI 255 248 220 255))
  let house  := above roof walls
  let trunk  := rectangle 14 32 solid brown
  let crown  := above (triangle 48 solid green) (above (triangle 58 solid (dim green)) trunk)
  let label  := text "htdp-lean" 20 navy
  placeImages
    [ (sun, 265, 42)
    , (house, 125, 118)
    , (crown, 230, 128)
    , (label, 72, 26)
    ] bg

private def transformsExample : Image :=
  let gap := rectangle 14 1 solid transparent
  let tri := rightTriangle 45 60 solid indigo
  let row := besides
    [ frame tri
    , gap
    , frame (flipHorizontal tri)
    , gap
    , frame (flipVertical tri)
    , gap
    , frame (rotate 45 tri)
    , gap
    , frame (scaleXY 1.4 0.7 tri)
    ]
  let pad := rectangle 1 14 solid transparent
  aboves [pad, beside gap (beside row gap), pad]

def main (args : List String) : IO Unit := do
  let dir := args.headD "examples"
  saveSvg s!"{dir}/rainbow.svg"    rainbowExample
  saveSvg s!"{dir}/shapes.svg"     shapesGallery
  saveSvg s!"{dir}/sierpinski.svg" (sierpinski 6 (triangle 8 solid blue))
  saveSvg s!"{dir}/scene.svg"      sceneExample
  saveSvg s!"{dir}/transforms.svg" transformsExample
  IO.println s!"Wrote 5 example SVGs to {dir}/"

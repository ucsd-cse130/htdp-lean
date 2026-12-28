# `htdp-lean`

A zero-dependency Lean 4 port of Racket's [`2htdp/image`](https://docs.racket-lang.org/teachpack/2htdpimage.html) (and Haskell's [`htdp-image`](https://hackage.haskell.org/package/htdp-image)) functional image library, exporting clean standalone SVGs.

Made with `agy` + `neon`.

Designed for teaching functional programming (recursion, algebraic data types, and higher-order functions) in Lean 4 without heavy native or JavaScript dependencies.

## Showcase

| Shapes | Scene (`placeImages`, `text`, `crop`) |
| :---: | :---: |
| ![Shapes gallery](examples/shapes.svg) | ![House scene](examples/scene.svg) |

| Transforms (`flip*`, `rotate`, `scaleXY`, `frame`) | Sierpinski Triangle (`above`, `beside`) |
| :---: | :---: |
| ![Transforms](examples/transforms.svg) | ![Sierpinski triangle](examples/sierpinski.svg) |

## Installation

Add `htdp` to your project's `lakefile.toml`:

```toml
[[require]]
name = "htdp"
git = "https://github.com/ucsd-cse130/htdp-lean"
rev = "main"
```

(Or point to a local checkout via `path = "../htdp-lean"`.)

## Quick Start

```lean
import Htdp

open Htdp

def sierpinski : Nat → Image → Image
  | 0,     base => base
  | n + 1, base =>
    let t := sierpinski n base
    above t (beside t t)

def main : IO Unit :=
  saveSvg "sierpinski.svg" (sierpinski 6 (triangle 8 solid blue))
```

## API Overview

### Shapes (`Htdp.Shape`)
- `emptyImage : Image`
- `circle (r : Float) (mode : Mode) (color : Color) : Image`
- `ellipse (w h : Float) (mode : Mode) (color : Color) : Image`
- `square (size : Float) (mode : Mode) (color : Color) : Image`
- `rectangle (w h : Float) (mode : Mode) (color : Color) : Image`
- `triangle (sideLength : Float) (mode : Mode) (color : Color) : Image`
- `rightTriangle (w h : Float) (mode : Mode) (color : Color) : Image`
- `isoscelesTriangle (sideLength angleDeg : Float) (mode : Mode) (color : Color) : Image`
- `rhombus (sideLength angleDeg : Float) (mode : Mode) (color : Color) : Image`
- `regularPolygon (sideLength : Float) (sides : Nat) (mode : Mode) (color : Color) : Image`
- `star (sideLength : Float) (mode : Mode) (color : Color) : Image`
- `starPolygon (sideLength : Float) (pointCount stepCount : Nat) (mode : Mode) (color : Color) : Image`
- `polygon (pts : List (Float × Float)) (mode : Mode) (color : Color) : Image`
- `line (x y : Float) (color : Color) : Image`
- `addLine (image : Image) (x0 y0 x1 y1 : Float) (color : Color) : Image`
- `text (content : String) (fontSize : Float) (color : Color) : Image`
- `emptyScene (w h : Float) : Image`
- Drawing modes: `solid`, `outline`

### Combinators (`Htdp.Combinator`)
- Alignments: `low`, `mid`, `high`
- `overlay`, `overlayAlign`, `overlayOffset`, `overlayAlignOffset`, `overlayXY`
- `underlay`, `underlayAlign`, `underlayOffset`, `underlayAlignOffset`, `underlayXY`
- `beside`, `besides`, `besideAlign`, `besidesAlign`
- `above`, `aboves`, `aboveAlign`, `abovesAlign`
- `crop`, `placeImage`, `placeImageAlign`, `placeImages`, `placeImagesAlign`

### Dimensions, Transforms & Colors (`Htdp.Data.Image`)
- `width`, `height`, `flatten`
- `rotate`, `scale`, `scaleXY`, `flipHorizontal`, `flipVertical`, `frame`
- `makeColor`, `makeColorI`, `rgbaOfColor`, `mixColors`, `addColors`
- `withRed`, `withGreen`, `withBlue`, `withAlpha`, `greyN`, `dim`, `bright`, `light`, `dark`
- Named colors: `transparent`, `black`, `white`, `red`, `green`, `blue`, `yellow`, `cyan`, `magenta`, `violet`, `azure`, `aquamarine`, `chartreuse`, `orange`, `gray`/`grey`, `silver`, `purple`, `indigo`, `pink`, `brown`, `gold`, `navy`, `teal`, `coral`, `crimson`, `lime`

### Rendering (`Htdp.Render`)
- `toSvg (img : Image) : String` — standalone SVG with white background
- `toSvgWithBg (bg : Option Color) (img : Image) : String` — custom or transparent (`none`) background
- `saveSvg (path : System.FilePath) (img : Image) (bg : Option Color := some white) : IO Unit`

## Building & Running Tests / Examples

```shell
lake build                                  # builds Htdp and runs all #guard tests in HtdpTests
lake exe htdp-examples                      # regenerates examples/*.svg
lake exe htdp-examples /path/to/output-dir  # generates examples in output-dir

```

## License

MIT — see [LICENSE](LICENSE).

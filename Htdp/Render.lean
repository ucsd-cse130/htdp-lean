import Htdp.Data.Image

/-!
  # `Htdp.Render`

  Zero-dependency SVG renderer for `Htdp.Image`.
  Provides `fmtFloat`, `toSvg`, `toSvgWithBg`, and `saveSvg`.
-/

namespace Htdp

/-- Format a `Float` cleanly to 2 decimal places (avoiding scientific notation in SVG). -/
def fmtFloat (x : Float) : String :=
  if x.isNaN || x.isInf then "0"
  else
    let neg := x < 0.0
    let ax := Float.abs x
    let scaled := (ax * 100.0 + 0.5).floor.toUInt64.toNat
    let whole := scaled / 100
    let frac  := scaled % 100
    let sgn := if neg && scaled != 0 then "-" else ""
    if frac == 0 then
      s!"{sgn}{whole}"
    else if frac % 10 == 0 then
      s!"{sgn}{whole}.{frac / 10}"
    else if frac < 10 then
      s!"{sgn}{whole}.0{frac}"
    else
      s!"{sgn}{whole}.{frac}"

private def escapeXml (s : String) : String :=
  String.ofList <| s.toList.flatMap fun c =>
    match c with
    | '&'  => "&amp;".toList
    | '<'  => "&lt;".toList
    | '>'  => "&gt;".toList
    | '"'  => "&quot;".toList
    | '\'' => "&#39;".toList
    | _    => [c]

private def modeAttrs (mode : Mode) (color : Color) : String :=
  let rgb := color.toSvgRgb
  let opAttr := if color.a < 0.999 then s!" opacity=\"{fmtFloat color.a}\"" else ""
  match mode with
  | .solid   => s!"fill=\"{rgb}\" stroke=\"none\"{opAttr}"
  | .outline => s!"fill=\"none\" stroke=\"{rgb}\" stroke-width=\"1\"{opAttr}"

private structure SvgState where
  defs   : Array String := #[]
  body   : Array String := #[]
  nextId : Nat := 0

private def renderSvgAux (img : Image) (ox oy : Float) : StateM SvgState Unit := do
  match img with
  | .empty => pure ()
  | .prim _ _ p =>
    let elem := match p with
      | .circle r mode color =>
        s!"  <circle cx=\"{fmtFloat ox}\" cy=\"{fmtFloat oy}\" r=\"{fmtFloat r}\" {modeAttrs mode color}/>"
      | .ellipse rx ry mode color =>
        s!"  <ellipse cx=\"{fmtFloat ox}\" cy=\"{fmtFloat oy}\" rx=\"{fmtFloat rx}\" ry=\"{fmtFloat ry}\" {modeAttrs mode color}/>"
      | .rect w h mode color =>
        let x := ox - w / 2.0
        let y := oy - h / 2.0
        s!"  <rect x=\"{fmtFloat x}\" y=\"{fmtFloat y}\" width=\"{fmtFloat w}\" height=\"{fmtFloat h}\" {modeAttrs mode color}/>"
      | .polygon pts mode color =>
        let ptsStr := " ".intercalate (pts.map fun (px, py) => s!"{fmtFloat (ox + px)},{fmtFloat (oy + py)}")
        s!"  <polygon points=\"{ptsStr}\" {modeAttrs mode color}/>"
      | .line x0 y0 x1 y1 color =>
        let opAttr := if color.a < 0.999 then s!" stroke-opacity=\"{fmtFloat color.a}\"" else ""
        s!"  <line x1=\"{fmtFloat (ox + x0)}\" y1=\"{fmtFloat (oy + y0)}\" x2=\"{fmtFloat (ox + x1)}\" y2=\"{fmtFloat (oy + y1)}\" stroke=\"{color.toSvgRgb}\" stroke-width=\"1\"{opAttr}/>"
      | .text content fontSize color =>
        let opAttr := if color.a < 0.999 then s!" opacity=\"{fmtFloat color.a}\"" else ""
        s!"  <text x=\"{fmtFloat ox}\" y=\"{fmtFloat oy}\" font-size=\"{fmtFloat fontSize}\" font-family=\"sans-serif\" text-anchor=\"middle\" dominant-baseline=\"central\" fill=\"{color.toSvgRgb}\"{opAttr}>{escapeXml content}</text>"
    modify fun st => { st with body := st.body.push elem }
  | .compose _ _ dxTop dyTop top dxBot dyBot bot =>
    renderSvgAux bot (ox + dxBot) (oy + dyBot)
    renderSvgAux top (ox + dxTop) (oy + dyTop)
  | .rotated _ _ deg inner =>
    modify fun st => { st with body := st.body.push s!"  <g transform=\"translate({fmtFloat ox},{fmtFloat oy}) rotate({fmtFloat (-deg)})\">" }
    renderSvgAux inner 0.0 0.0
    modify fun st => { st with body := st.body.push "  </g>" }
  | .scaled _ _ sx sy inner =>
    modify fun st => { st with body := st.body.push s!"  <g transform=\"translate({fmtFloat ox},{fmtFloat oy}) scale({fmtFloat sx},{fmtFloat sy})\">" }
    renderSvgAux inner 0.0 0.0
    modify fun st => { st with body := st.body.push "  </g>" }
  | .clipped w h dx dy inner =>
    let st ← get
    let cid := s!"htdp-clip-{st.nextId}"
    let clipX := ox - w / 2.0
    let clipY := oy - h / 2.0
    let defStr := s!"    <clipPath id=\"{cid}\"><rect x=\"{fmtFloat clipX}\" y=\"{fmtFloat clipY}\" width=\"{fmtFloat w}\" height=\"{fmtFloat h}\"/></clipPath>"
    set { st with
      nextId := st.nextId + 1
      defs := st.defs.push defStr
      body := st.body.push s!"  <g clip-path=\"url(#{cid})\">"
    }
    renderSvgAux inner (ox + dx) (oy + dy)
    modify fun st => { st with body := st.body.push "  </g>" }

/-- Render an `Image` to a standalone SVG string with an optional background color
    (`none` for transparent background). Small images (`< 100px`) are scaled up to
    at least 100px while preserving their exact `viewBox` coordinates. -/
def toSvgWithBg (bg : Option Color) (img : Image) : String :=
  let w := width img
  let h := height img
  let vw := if w <= 0.0 then 100.0 else w
  let vh := if h <= 0.0 then 100.0 else h
  let scaleFactor :=
    if w > 0.0 && h > 0.0 && w < 100.0 && h < 100.0 then
      max (100.0 / w) (100.0 / h)
    else
      1.0
  let outW := vw * scaleFactor
  let outH := vh * scaleFactor
  let (_, st) := (renderSvgAux img (vw / 2.0) (vh / 2.0)).run {}
  let header := #[
    s!"<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"{fmtFloat outW}\" height=\"{fmtFloat outH}\" viewBox=\"0 0 {fmtFloat vw} {fmtFloat vh}\">"
  ]
  let defsPart :=
    if st.defs.isEmpty then #[]
    else #["  <defs>"] ++ st.defs ++ #["  </defs>"]
  let bgPart :=
    match bg with
    | none => #[]
    | some c =>
      let opAttr := if c.a < 0.999 then s!" opacity=\"{fmtFloat c.a}\"" else ""
      #[s!"  <rect width=\"{fmtFloat vw}\" height=\"{fmtFloat vh}\" fill=\"{c.toSvgRgb}\"{opAttr}/>"]
  let all := header ++ defsPart ++ bgPart ++ st.body ++ #["</svg>"]
  "\n".intercalate all.toList ++ "\n"

/-- Render an `Image` to a standalone SVG string on a white background. -/
def toSvg (img : Image) : String :=
  toSvgWithBg (some white) img

/-- Save an `Image` to disk as an SVG file (creating parent directories as needed). -/
def saveSvg (path : System.FilePath) (img : Image) (bg : Option Color := some white) : IO Unit := do
  if let some dir := path.parent then
    if dir.toString != "" then
      IO.FS.createDirAll dir
  IO.FS.writeFile path (toSvgWithBg bg img)

end Htdp

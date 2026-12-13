import Buffalo.Chart
import Buffalo.Yield

namespace Buffalo.Svg

structure Point where
  x : Int
  y : Int
  deriving Repr, DecidableEq, Inhabited

def tag (name : String) (attrs : List (String × String)) (body : String := "") : String :=
  let attrs := String.join (attrs.map fun (k, v) => s!" {k}=\"{v}\"")
  s!"<{name}{attrs}>{body}</{name}>"

def label : Sym -> String
  | .np .sg => "NP sg"
  | .np .pl => "NP pl"
  | sym     => sym.label

def nodeKey (node : Node) : String :=
  s!"{label node.sym}-{node.length}"

def stepKey (step : Step) : String :=
  s!"{nodeKey step.node}>{",".intercalate (step.parts.map nodeKey)}"

def color : Sym -> String
  | .word _ => "#57606a"
  | .np .sg => "#0a7ea4"
  | .np .pl => "#1a7f37"
  | .rc     => "#9a6700"
  | .vp     => "#8250df"
  | .s      => "#cf222e"

def column : Sym -> Int
  | .vp     => 0
  | .np .sg => 2
  | .np .pl => 4
  | .rc     => 6
  | V       => 1
  | PN      => 3
  | N       => 5
  | .s      => 3

def row (n : Nat) (node : Node) : Int :=
  match node.sym with
  | .s      => 0
  | .word _ => n + 1
  | _       => n + 1 - node.length

def left : Int := 150
def top : Int := 50
def columnGap : Int := 120
def rowGap : Int := 150
def halfWidth : Int := 46
def halfHeight : Int := 20

def center (n : Nat) (node : Node) : Point :=
  { x := left + column node.sym * columnGap, y := top + row n node * rowGap }

def curve (stroke : String) (a b : Point) : String :=
  let bend := (b.y - a.y) / 2
  let bow := if b.y - a.y > rowGap && (b.x - a.x).natAbs ≤ columnGap.natAbs then 110 else 0
  tag "path"
    [ ("d", s!"M{a.x} {a.y} C{a.x + bow} {a.y + bend} {b.x + bow} {b.y - bend} {b.x} {b.y}")
    , ("stroke", stroke)
    , ("stroke-width", "1.5")
    , ("stroke-opacity", "0.55")
    , ("fill", "none")
    ]

def alternative (n : Nat) (node : Node) (total index : Nat) (parts : List Node) : String :=
  let origin := center n node
  let bottom := { origin with y := origin.y + halfHeight }
  let spread := (2 * (index : Int) + 1 - total) * 9
  let dot := { x := origin.x + spread, y := bottom.y + 20 : Point }
  let ends := parts.map fun part =>
    let c := center n part
    { c with y := c.y - halfHeight }
  let stroke := color node.sym
  match ends with
  | []  => ""
  | [e] => curve stroke bottom e
  | _   =>
    curve stroke bottom dot
      ++ String.join (ends.map (curve stroke dot))
      ++ tag "circle" [("cx", s!"{dot.x}"), ("cy", s!"{dot.y}"), ("r", "4"), ("fill", stroke)]

def edges (n : Nat) (p : Packed) : String :=
  String.join (p.alts.zipIdx.map fun (parts, i) =>
    tag "g" [("class", "alt"), ("data-alt", stepKey ⟨p.node, parts⟩)]
      (alternative n p.node p.alts.length i parts))

def text (p : Point) (size anchor fill body : String) : String :=
  tag "text"
    [("x", s!"{p.x}"), ("y", s!"{p.y}"), ("font-size", size), ("text-anchor", anchor), ("fill", fill)]
    body

def box (n : Nat) (trees : Nat) (node : Node) : String :=
  let c := center n node
  tag "g" [("class", "node"), ("data-node", nodeKey node)] <|
    tag "rect"
      [ ("x", s!"{c.x - halfWidth}")
      , ("y", s!"{c.y - halfHeight}")
      , ("width", s!"{2 * halfWidth}")
      , ("height", s!"{2 * halfHeight}")
      , ("rx", "8")
      , ("fill", "white")
      , ("stroke", color node.sym)
      , ("stroke-width", "2")
      ]
      ++ text { c with y := c.y - 2 } "14" "middle" (color node.sym) (label node.sym)
      ++ text { c with y := c.y + 13 } "11" "middle" "#57606a" (if trees = 1 then "1 tree" else s!"{trees} trees")

def rowLabel (n : Nat) (i : Nat) : String :=
  let body :=
    if i = 0 then s!"sentence ({n})"
    else if i = n + 1 then "words"
    else if i = n then "1 word"
    else s!"{n + 1 - i} words"
  text { x := 12, y := top + i * rowGap + 5 } "13" "start" "#57606a" body

def render (n : Nat) : String :=
  let packed := forest n
  let counts := Chart.build counting n
  let width := left + 6 * columnGap + halfWidth + 24
  let height := top + (n + 1) * rowGap + halfHeight + 24
  tag "svg"
    [ ("xmlns", "http://www.w3.org/2000/svg")
    , ("viewBox", s!"0 0 {width} {height}")
    , ("width", s!"{width}")
    , ("height", s!"{height}")
    , ("font-family", "system-ui, sans-serif")
    ]
    (tag "rect" [("width", "100%"), ("height", "100%"), ("fill", "white")]
      ++ String.join ((List.range (n + 2)).map (rowLabel n))
      ++ String.join (packed.map (edges n))
      ++ String.join (packed.map fun p => box n (counts.lookup counting p.node) p.node))

end Buffalo.Svg

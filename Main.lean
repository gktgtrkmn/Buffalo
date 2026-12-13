import Buffalo

open Buffalo Rule in
def wikipedia : Tree .s :=
  decl (relative (buffaloBison .pn .n) (clause (buffaloBison .pn .n) .v))
       (trans .v (buffaloBison .pn .n))

open Buffalo in
def styles : List Style :=
  [ {}
  , { group := Sym.parens }
  , { spell := Lex.gloss }
  , { spell := Lex.gloss, group := Sym.parens }
  , { spell := Lex.gloss, group := Sym.labelled }
  ]

def usage : String :=
  "usage: buffalo [count N | list N | svg N | html N]"

open Buffalo in
def run : String -> Nat -> Option (List String)
  | "count", n => some [toString (count n)]
  | "list", n  => some ((sentences n).map (·.render { spell := Lex.gloss }))
  | "svg", n   => some [Svg.render n]
  | "html", n  => some [Page.render n]
  | _, _       => none

def main : List String -> IO UInt32
  | [] => do
    styles.forM (IO.println <| wikipedia.render ·)
    return 0
  | [command, n] =>
    match n.toNat?.bind (run command) with
    | some lines => do
      lines.forM (IO.println ·)
      return 0
    | none => do
      IO.eprintln usage
      return 1
  | _ => do
    IO.eprintln usage
    return 1

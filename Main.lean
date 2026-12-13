import Buffalo

open Buffalo in
def wikipedia : S :=
  .decl (.rc (.pnN .buffalo .buffalo) (.mk (.pnN .buffalo .buffalo) .buffalo))
        (.trans .buffalo (.pnN .buffalo .buffalo))

open Buffalo in
def styles : List Style :=
  [ {}
  , { group := Cat.parens }
  , { spell := Lex.gloss }
  , { spell := Lex.gloss, group := Cat.parens }
  , { spell := Lex.gloss, group := Cat.labelled }
  ]

def main : IO Unit :=
  styles.forM (IO.println <| wikipedia.render ·)

import Buffalo

open Buffalo in
def wikipedia : S :=
  .decl (.rc (.pnN .buffalo .buffalo) (.mk (.pnN .buffalo .buffalo) .buffalo))
        (.trans .buffalo (.pnN .buffalo .buffalo))

def main : IO Unit :=
  IO.println wikipedia.render

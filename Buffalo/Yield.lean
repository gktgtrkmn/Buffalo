import Buffalo.Grammar

namespace Buffalo

inductive Lex where
  | word (w : Word)
  | people
  | that
  deriving Repr, DecidableEq, Inhabited

structure Piece where
  text : String
  sym  : Option Sym := none
  deriving Repr, DecidableEq, Inhabited

structure Chunk where
  before : List Piece := []
  word   : Piece
  after  : List Piece := []
  deriving Repr, DecidableEq, Inhabited

def Chunk.pieces (c : Chunk) : List Piece :=
  c.before ++ c.word :: c.after

def Chunk.capitalize (c : Chunk) : Chunk :=
  { c with word.text := c.word.text.capitalize }

def Chunk.claim (sym : Sym) (c : Chunk) : Chunk :=
  { c with word.sym := c.word.sym <|> some sym }

def Chunk.enclose (l r : String) (sym : Sym) (cs : List Chunk) : List Chunk :=
  cs.modifyHead (fun c => { c with before := ⟨l, sym⟩ :: c.before })
    |>.modify (cs.length - 1) (fun c => { c with after := c.after ++ [⟨r, sym⟩] })

def Lex.literal : Lex -> List String
  | .word .city => ["Buffalo"]
  | .word _     => ["buffalo"]
  | _           => []

def Lex.gloss : Lex -> List String
  | .word .city => ["Buffalo"]
  | .word .noun => ["bison"]
  | .word .verb => ["bully"]
  | .people     => ["people"]
  | .that       => ["that"]

def Sym.label : Sym -> String
  | .word .city => "PN"
  | .word .noun => "N"
  | .word .verb => "V"
  | .np _       => "NP"
  | .rc         => "RC"
  | .vp         => "VP"
  | .s          => "S"

def Sym.flat : Sym -> List Chunk -> List Chunk :=
  fun _ => id

def Sym.parens : Sym -> List Chunk -> List Chunk :=
  Chunk.enclose "(" ")"

def Sym.labelled : Sym -> List Chunk -> List Chunk :=
  fun sym => Chunk.enclose s!"[{sym.label} " "]" sym

structure Style where
  spell : Lex -> List String := Lex.literal
  group : Sym -> List Chunk -> List Chunk := Sym.flat

def Style.leaf (st : Style) (l : Lex) : List Chunk :=
  (st.spell l).map ({ word := { text := · } })

def Rule.before {sym : Sym} {syms : List Sym} : Rule sym syms -> List Lex
  | .clause => [.that]
  | _       => []

def Rule.after {sym : Sym} {syms : List Sym} : Rule sym syms -> List Lex
  | .people => [.people]
  | _       => []

mutual
  def Tree.yield {sym : Sym} (st : Style) : Tree sym -> List Chunk
    | .word w          => st.leaf (.word w)
    | .node rule parts =>
      st.group sym <|
        (rule.before.flatMap st.leaf ++ parts.yield st ++ rule.after.flatMap st.leaf).map (Chunk.claim sym)

  def Parts.yield {syms : List Sym} (st : Style) : Parts syms -> List Chunk
    | .nil            => []
    | .cons head tail => head.yield st ++ tail.yield st
end

def Tree.pieces {sym : Sym} (t : Tree sym) (st : Style := {}) : List Piece :=
  let chunks := (t.yield st).map (Chunk.claim sym)
  let line := fun (cs : List Chunk) => [⟨" ", none⟩].intercalate (cs.map Chunk.pieces)
  match sym with
  | .s => line (chunks.modifyHead Chunk.capitalize) ++ [⟨".", some .s⟩]
  | _  => line chunks

def Tree.render {sym : Sym} (t : Tree sym) (st : Style := {}) : String :=
  String.join ((t.pieces st).map Piece.text)

end Buffalo

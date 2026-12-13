import Buffalo.Grammar

namespace Buffalo

inductive Lex where
  | word (w : Word)
  | people
  | that
  deriving Repr, DecidableEq, Inhabited

structure Chunk where
  before : String := ""
  text   : String
  after  : String := ""
  deriving Repr, DecidableEq, Inhabited

def Chunk.toString (c : Chunk) : String :=
  c.before ++ c.text ++ c.after

def Chunk.capitalize (c : Chunk) : Chunk :=
  { c with text := c.text.capitalize }

def Chunk.enclose (l r : String) (cs : List Chunk) : List Chunk :=
  cs.modifyHead (fun c => { c with before := l ++ c.before })
    |>.modify (cs.length - 1) (fun c => { c with after := c.after ++ r })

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
  fun _ => Chunk.enclose "(" ")"

def Sym.labelled : Sym -> List Chunk -> List Chunk :=
  fun sym => Chunk.enclose s!"[{sym.label} " "]"

structure Style where
  spell : Lex -> List String := Lex.literal
  group : Sym -> List Chunk -> List Chunk := Sym.flat

def Style.leaf (st : Style) (l : Lex) : List Chunk :=
  (st.spell l).map ({ text := · })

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
      st.group sym (rule.before.flatMap st.leaf ++ parts.yield st ++ rule.after.flatMap st.leaf)

  def Parts.yield {syms : List Sym} (st : Style) : Parts syms -> List Chunk
    | .nil            => []
    | .cons head tail => head.yield st ++ tail.yield st
end

def Tree.render (t : Tree .s) (st : Style := {}) : String :=
  " ".intercalate ((t.yield st).modifyHead Chunk.capitalize |>.map Chunk.toString) ++ "."

end Buffalo

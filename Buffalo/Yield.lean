import Buffalo.Grammar

namespace Buffalo

inductive Lex where
  | word (w : Word)
  | people
  | that
  deriving Repr, DecidableEq, Inhabited

inductive Cat where
  | np
  | rc
  | vp
  | s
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

def Cat.label : Cat -> String
  | .np => "NP"
  | .rc => "RC"
  | .vp => "VP"
  | .s  => "S"

def Cat.flat : Cat -> List Chunk -> List Chunk :=
  fun _ => id

def Cat.parens : Cat -> List Chunk -> List Chunk :=
  fun _ => Chunk.enclose "(" ")"

def Cat.labelled : Cat -> List Chunk -> List Chunk :=
  fun c => Chunk.enclose s!"[{c.label} " "]"

structure Style where
  spell : Lex -> List String := Lex.literal
  group : Cat -> List Chunk -> List Chunk := Cat.flat

def Style.leaf (st : Style) (l : Lex) : List Chunk :=
  (st.spell l).map ({ text := · })

def Reading.yield {k : Number} (st : Style) : Reading k -> List Chunk
  | .city   => st.leaf (.word .city)
  | .people => st.leaf (.word .city) ++ st.leaf .people

mutual
  def NP.yield {k : Number} (st : Style) : NP k -> List Chunk
    | .n _       => st.group .np (st.leaf (.word .noun))
    | .pnN _ _   => st.group .np (st.leaf (.word .city) ++ st.leaf (.word .noun))
    | .pn r _    => st.group .np (r.yield st)
    | .rc np rc  => st.group .np (np.yield st ++ rc.yield st)

  def RC.yield (st : Style) : RC -> List Chunk
    | .mk np _ => st.group .rc (st.leaf .that ++ np.yield st ++ st.leaf (.word .verb))
end

def VP.yield (st : Style) : VP -> List Chunk
  | .intrans _   => st.group .vp (st.leaf (.word .verb))
  | .trans _ obj => st.group .vp (st.leaf (.word .verb) ++ obj.yield st)

def S.yield (st : Style) : S -> List Chunk
  | .decl subj vp => st.group .s (subj.yield st ++ vp.yield st)
  | .imp vp       => st.group .s (vp.yield st)

def S.render (s : S) (st : Style := {}) : String :=
  " ".intercalate ((s.yield st).modifyHead Chunk.capitalize |>.map Chunk.toString) ++ "."

end Buffalo

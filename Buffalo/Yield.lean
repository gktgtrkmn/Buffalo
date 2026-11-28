import Buffalo.Grammar

namespace Buffalo

def Word.toString : Word -> String
  | .city => "Buffalo"
  | _     => "buffalo"

mutual
  def NP.yield {k : Number} : NP k -> List Word
    | .n _       => [.noun]
    | .pnN _ _   => [.city, .noun]
    | .pn _ _    => [.city]
    | .rc np rc  => np.yield ++ rc.yield

  def RC.yield : RC -> List Word
    | .mk np _ => np.yield ++ [.verb]
end

def VP.yield : VP -> List Word
  | .intrans _   => [.verb]
  | .trans _ obj => .verb :: obj.yield

def S.yield : S -> List Word
  | .decl subj vp => subj.yield ++ vp.yield
  | .imp vp       => vp.yield

def S.render (s : S) : String :=
  let txt := " ".intercalate (s.yield.map Word.toString)
  txt.capitalize ++ "."

end Buffalo

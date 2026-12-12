import Buffalo.Grammar

namespace Buffalo

def Word.toString : Word -> String
  | .city => "Buffalo"
  | _     => "buffalo"

inductive Token where
  | word (w : Word)
  | lparen
  | rparen
  deriving Repr, DecidableEq, Inhabited

def Token.toString : Token -> String
  | .word w => w.toString
  | .lparen => "("
  | .rparen => ")"

def Token.spaced : Token -> Token -> Bool
  | .lparen, _ => false
  | _, .rparen => false
  | _, _       => true

def Token.paren (ts : List Token) : List Token :=
  .lparen :: ts ++ [.rparen]

def Token.join (ts : List Token) : String :=
  let seps := "" :: (ts.zip ts.tail).map fun (a, b) => if Token.spaced a b then " " else ""
  String.join (List.zipWith (· ++ ·) seps (ts.map Token.toString))

mutual
  def NP.yield {k : Number} : NP k -> List Token
    | .n _       => Token.paren [.word .noun]
    | .pnN _ _   => Token.paren [.word .city, .word .noun]
    | .pn _ _    => Token.paren [.word .city]
    | .rc np rc  => Token.paren (np.yield ++ rc.yield)

  def RC.yield : RC -> List Token
    | .mk np _ => Token.paren (np.yield ++ [.word .verb])
end

def VP.yield : VP -> List Token
  | .intrans _   => Token.paren [.word .verb]
  | .trans _ obj => Token.paren (.word .verb :: obj.yield)

def S.yield : S -> List Token
  | .decl subj vp => Token.paren (subj.yield ++ vp.yield)
  | .imp vp       => Token.paren vp.yield

def S.render (s : S) : String :=
  let (opens, rest) := (Token.join s.yield).toList.span (· == '(')
  String.ofList (opens ++ (String.ofList rest).capitalize.toList) ++ "."

end Buffalo

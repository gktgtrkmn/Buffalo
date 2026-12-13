namespace Buffalo

inductive Word where
  | city                         -- PN: "Buffalo"
  | noun                         -- N: "buffalo" (bison)
  | verb                         -- V: "buffalo" (to bully)
  deriving Repr, DecidableEq, Inhabited

inductive Number where
  | sg                           -- Buffalo (the city)
  | pl                           -- buffalo (bison)
  deriving Repr, DecidableEq, Inhabited

inductive Sym where
  | word (w : Word)
  | np (k : Number)
  | rc
  | vp
  | s
  deriving Repr, DecidableEq, Inhabited

@[match_pattern] abbrev PN : Sym := .word .city
@[match_pattern] abbrev N  : Sym := .word .noun
@[match_pattern] abbrev V  : Sym := .word .verb

inductive Rule : Sym -> List Sym -> Type where
  | bison : Rule (.np .pl) [N]                        -- NP -> N
  | buffaloBison : Rule (.np .pl) [PN, N]             -- NP -> PN N
  | city : Rule (.np .sg) [PN]                        -- the city
  | people : Rule (.np .pl) [PN]                      -- the people / team of Buffalo
  | relative {k : Number} : Rule (.np k) [.np k, .rc] -- NP -> NP RC
  | clause : Rule .rc [.np .pl, V]                    -- RC -> NP V   (NP is the clause's subject)
  | intrans : Rule .vp [V]                            -- VP -> V
  | trans {k : Number} : Rule .vp [V, .np k]          -- VP -> V NP
  | decl : Rule .s [.np .pl, .vp]                     -- S -> NP VP   (subject must agree with "buffalo")
  | imp : Rule .s [.vp]                               -- S -> VP
  deriving Repr

mutual

  inductive Tree : Sym -> Type where
    | word (w : Word) : Tree (.word w)
    | node {sym : Sym} {syms : List Sym} (rule : Rule sym syms) (parts : Parts syms) : Tree sym
    deriving Repr

  inductive Parts : List Sym -> Type where
    | nil : Parts []
    | cons {sym : Sym} {syms : List Sym} (head : Tree sym) (tail : Parts syms) : Parts (sym :: syms)
    deriving Repr

end

abbrev Tree.pn : Tree PN := .word .city
abbrev Tree.n  : Tree N  := .word .noun
abbrev Tree.v  : Tree V  := .word .verb

abbrev Builder (sym : Sym) : List Sym -> Type
  | []           => Tree sym
  | part :: rest => Tree part -> Builder sym rest

def Builder.make {sym : Sym} : (syms : List Sym) -> (Parts syms -> Tree sym) -> Builder sym syms
  | [], f        => f .nil
  | _ :: rest, f => fun t => Builder.make rest (f <| .cons t ·)

instance {sym : Sym} {syms : List Sym} : CoeFun (Rule sym syms) fun _ => Builder sym syms where
  coe rule := Builder.make syms (.node rule)

end Buffalo

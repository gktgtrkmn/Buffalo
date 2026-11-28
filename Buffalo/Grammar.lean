namespace Buffalo

inductive Word where
  | city                         -- PN: "Buffalo"
  | noun                         -- N: "buffalo" (bison)
  | verb                         -- V: "buffalo" (to bully)
  deriving Repr, DecidableEq, Inhabited

/-- A leaf of category `c`.-/
inductive Leaf: Word -> Type where
  | buffalo {c : Word} : Leaf c
  deriving Repr, DecidableEq

abbrev PN := Leaf .city
abbrev N  := Leaf .noun
abbrev V  := Leaf .verb

inductive Number where
  | sg                           -- Buffalo (the city)
  | pl                           -- buffalo (bison)
  deriving Repr, DecidableEq, Inhabited

inductive Reading : Number -> Type where
  | city : Reading .sg          -- the city
  | people : Reading .pl        -- the people / team of Buffalo
  deriving Repr

mutual

  inductive NP : Number -> Type where
    | n (n : N) : NP .pl                                -- NP -> N
    | pnN (pn : PN) (n : N) : NP .pl                    -- NP -> PN N
    | pn {k : Number} (r : Reading k) (pn : PN) : NP k  -- NP -> PN
    | rc {k : Number} (np : NP k) (rc : RC) : NP k      -- NP -> NP RC
    deriving Repr

  inductive RC where
    | mk (np : NP .pl) (v : V)  -- RC -> NP V   (NP is the clause's subject)
    deriving Repr

end

inductive VP where
  | intrans (v : V)                           -- VP -> V
  | trans (v : V) {k : Number} (obj : NP k)   -- VP -> V NP

inductive S where
  | decl (subj : NP .pl) (vp : VP)  -- S -> NP VP   (subject must agree with "buffalo")
  | imp (vp : VP)                   -- S -> VP

end Buffalo

import Buffalo.Chart
import Buffalo.Yield

namespace Buffalo.Examples
open Buffalo

#guard (List.range 9).map count == [0, 1, 5, 8, 15, 34, 74, 190, 448]
#guard count 20 == 75847156

#guard (List.range 9).all fun n => (sentences n).length == count n

#guard (List.range 9).all fun n => (sentences n).all fun s =>
  (s.yield {}).length == n

#guard (List.range 9).all fun n =>
  let glosses := (sentences n).map (·.render { spell := Lex.gloss })
  glosses.eraseDups.length == glosses.length

#guard (sentences 2).map (·.render { spell := Lex.gloss }) ==
  [ "Bully Buffalo."
  , "Bully bison."
  , "Bully Buffalo people."
  , "Bison bully."
  , "Buffalo people bully."
  ]

#guard (sentences 8).any fun s => s.render { spell := Lex.gloss, group := Sym.labelled } ==
  "[S [NP [NP Buffalo bison] [RC that [NP Buffalo bison] bully]] [VP bully [NP Buffalo bison]]]."

#guard (List.range 9).all fun n => (sentences n).all (·.length == n)

#guard (List.range 7).all fun n =>
  let packed := forest n
  (sentences n).all fun t => t.steps.all fun step =>
    packed.any fun p => p.node = step.node && p.alts.contains step.parts

#guard forest 0 == []

#guard forest 2 ==
  [ ⟨⟨.s, 2⟩, [[⟨.vp, 2⟩], [⟨.np .pl, 1⟩, ⟨.vp, 1⟩]]⟩
  , ⟨⟨.vp, 2⟩, [[⟨V, 1⟩, ⟨.np .sg, 1⟩], [⟨V, 1⟩, ⟨.np .pl, 1⟩]]⟩
  , ⟨⟨.vp, 1⟩, [[⟨V, 1⟩]]⟩
  , ⟨⟨.np .pl, 1⟩, [[⟨N, 1⟩], [⟨PN, 1⟩]]⟩
  , ⟨⟨.np .sg, 1⟩, [[⟨PN, 1⟩]]⟩
  , ⟨⟨V, 1⟩, [[]]⟩
  , ⟨⟨N, 1⟩, [[]]⟩
  , ⟨⟨PN, 1⟩, [[]]⟩
  ]

end Buffalo.Examples

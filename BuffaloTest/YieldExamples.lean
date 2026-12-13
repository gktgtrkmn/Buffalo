import Buffalo.Yield

namespace Buffalo.Examples
open Buffalo

def nested : S :=
  .decl (.rc (.pnN .buffalo .buffalo) (.mk (.n .buffalo) .buffalo))
        (.trans .buffalo (.pn .city .buffalo))

#guard nested.render == "Buffalo buffalo buffalo buffalo buffalo Buffalo."
#guard nested.render { group := Cat.parens } == "(((Buffalo buffalo) ((buffalo) buffalo)) (buffalo (Buffalo)))."
#guard nested.render { spell := Lex.gloss } == "Buffalo bison that bison bully bully Buffalo."
#guard nested.render { group := Cat.parens, spell := Lex.gloss } == "(((Buffalo bison) (that (bison) bully)) (bully (Buffalo)))."
#guard nested.render { group := Cat.labelled, spell := Lex.gloss } ==
  "[S [NP [NP Buffalo bison] [RC that [NP bison] bully]] [VP bully [NP Buffalo]]]."

def people : S := .decl (.pn .people .buffalo) (.intrans .buffalo)

#guard people.render == "Buffalo buffalo."
#guard people.render { group := Cat.parens } == "((Buffalo) (buffalo))."
#guard people.render { spell := Lex.gloss } == "Buffalo people bully."
#guard people.render { group := Cat.parens, spell := Lex.gloss } == "((Buffalo people) (bully))."

def command : S := .imp (.trans .buffalo (.n .buffalo))

#guard command.render == "Buffalo buffalo."
#guard command.render { group := Cat.parens } == "((Buffalo (buffalo)))."
#guard command.render { spell := Lex.gloss } == "Bully bison."
#guard command.render { group := Cat.parens, spell := Lex.gloss } == "((Bully (bison)))."
#guard command.render { group := Cat.labelled } == "[S [VP Buffalo [NP buffalo]]]."

end Buffalo.Examples

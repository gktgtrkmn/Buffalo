import Buffalo.Yield

namespace Buffalo.Examples
open Buffalo Rule

def nested : Tree .s :=
  decl (relative (buffaloBison .pn .n) (clause (bison .n) .v))
       (trans .v (city .pn))

#guard nested.render == "Buffalo buffalo buffalo buffalo buffalo Buffalo."
#guard nested.render { group := Sym.parens } == "(((Buffalo buffalo) ((buffalo) buffalo)) (buffalo (Buffalo)))."
#guard nested.render { spell := Lex.gloss } == "Buffalo bison that bison bully bully Buffalo."
#guard nested.render { group := Sym.parens, spell := Lex.gloss } == "(((Buffalo bison) (that (bison) bully)) (bully (Buffalo)))."
#guard nested.render { group := Sym.labelled, spell := Lex.gloss } ==
  "[S [NP [NP Buffalo bison] [RC that [NP bison] bully]] [VP bully [NP Buffalo]]]."

def peopleBully : Tree .s := decl (people .pn) (intrans .v)

#guard peopleBully.render == "Buffalo buffalo."
#guard peopleBully.render { group := Sym.parens } == "((Buffalo) (buffalo))."
#guard peopleBully.render { spell := Lex.gloss } == "Buffalo people bully."
#guard peopleBully.render { group := Sym.parens, spell := Lex.gloss } == "((Buffalo people) (bully))."

def command : Tree .s := imp (trans .v (bison .n))

#guard command.render == "Buffalo buffalo."
#guard command.render { group := Sym.parens } == "((Buffalo (buffalo)))."
#guard command.render { spell := Lex.gloss } == "Bully bison."
#guard command.render { group := Sym.parens, spell := Lex.gloss } == "((Bully (bison)))."
#guard command.render { group := Sym.labelled } == "[S [VP Buffalo [NP buffalo]]]."

end Buffalo.Examples

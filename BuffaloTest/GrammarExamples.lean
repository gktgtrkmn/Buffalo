import Buffalo.Grammar

namespace Buffalo.Examples
open Buffalo Rule

-- "buffalo" (bison)
example : Tree (.np .pl) := bison .n

-- "Buffalo buffalo" (bison from Buffalo)
example : Tree (.np .pl) := buffaloBison .pn .n

-- "Buffalo" (the city, singular)
example : Tree (.np .sg) := city .pn

-- the city is never plural
#guard_msgs (drop info) in
#check_failure (city .pn : Tree (.np .pl))

-- bare "buffalo" is never singular
#guard_msgs (drop info) in
#check_failure (bison .n : Tree (.np .sg))

-- "buffalo [buffalo buffalo]" = bison [that bison bully] = plural
example : Tree (.np .pl) := relative (bison .n) (clause (bison .n) .v)

-- "Buffalo [Buffalo buffalo buffalo]" = the city [that Bufffalo bison bully] = singular
example : Tree (.np .sg) := relative (city .pn) (clause (buffaloBison .pn .n) .v)

-- "buffalo [buffalo buffalo] [buffalo buffalo]" = stacked relatives keep the index
example : Tree (.np .pl) := relative (relative (bison .n) (clause (bison .n) .v))
                                     (clause (bison .n) .v)

-- plural head cant yield a singular NP
#guard_msgs (drop info) in
#check_failure (relative (bison .n) (clause (bison .n) .v) : Tree (.np .sg))

-- "[that] buffalo buffalo" = [that] bison bully
example : Tree .rc := clause (bison .n) .v

-- "[that] Buffalo buffalo buffalo" = [that] Buffalo bison bully
example : Tree .rc := clause (buffaloBison .pn .n) .v

-- "[that] Buffalo buffalo" = [that] the city bully
#guard_msgs (drop info) in
#check_failure (clause (city .pn) .v)

example : Tree (.np .pl) := people .pn

example : Tree .rc := clause (relative (bison .n) (clause (bison .n) .v)) .v

example : Tree .vp := intrans .v

example : Tree .vp := trans .v (bison .n)

example : Tree .vp := trans .v (city .pn)

example : Tree .s := decl (bison .n) (intrans .v)

example : Tree .s := imp (intrans .v)

#guard_msgs (drop info) in
#check_failure (decl (city .pn) (intrans .v))

end Buffalo.Examples

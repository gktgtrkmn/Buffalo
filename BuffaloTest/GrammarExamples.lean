import Buffalo.Grammar

namespace Buffalo.Examples
open Buffalo

-- "buffalo" (bison)
example : NP .pl := .n .buffalo

-- "Buffalo buffalo" (bison from Buffalo)
example : NP .pl := .pnN .buffalo .buffalo

-- "Buffalo" (the city, singular)
example : NP .sg := .pn .city .buffalo

-- the city is never plural
#guard_msgs (drop info) in
#check_failure (NP.pn .city .buffalo : NP .pl)

-- bare "buffalo" is never singular
#guard_msgs (drop info) in
#check_failure (NP.n .buffalo : NP .sg)

-- "buffalo [buffalo buffalo]" = bison [that bison bully] = plural
example : NP .pl := .rc (.n .buffalo) (.mk (.n .buffalo) .buffalo)

-- "Buffalo [Buffalo buffalo buffalo]" = the city [that Bufffalo bison bully] = singular
example : NP .sg := .rc (.pn .city .buffalo) (.mk (.pnN .buffalo .buffalo) .buffalo)

-- "buffalo [buffalo buffalo] [buffalo buffalo]" = stacked relatives keep the index
example : NP .pl := .rc (.rc (.n .buffalo) (.mk (.n .buffalo) .buffalo))
                        (.mk (.n .buffalo) .buffalo)

-- plural head cant yield a singular NP
#guard_msgs (drop info) in
#check_failure (NP.rc (.n .buffalo) (.mk (.n .buffalo) .buffalo) : NP .sg)

-- "[that] buffalo buffalo" = [that] bison bully
example : RC := .mk (.n .buffalo) .buffalo

-- "[that] Buffalo buffalo buffalo" = [that] Buffalo bison bully
example : RC := .mk (.pnN .buffalo .buffalo) .buffalo

-- "[that] Buffalo buffalo" = [that] the city bully
#guard_msgs (drop info) in
#check_failure (RC.mk (.pn .city .buffalo) .buffalo)

example : NP .pl := .pn .people .buffalo

example : RC := .mk (.rc (.n .buffalo) (.mk (.n .buffalo) .buffalo)) .buffalo

example : VP := .intrans .buffalo

example : VP := .trans .buffalo (.n .buffalo)

example : VP := .trans .buffalo (.pn .city .buffalo)

example : S := .decl (.n .buffalo) (.intrans .buffalo)

example : S := .imp (.intrans .buffalo)

#guard_msgs (drop info) in
#check_failure (S.decl (.pn .city .buffalo) (.intrans .buffalo))

end Buffalo.Examples

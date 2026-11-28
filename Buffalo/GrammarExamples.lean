import Buffalo.Grammar

namespace Buffalo.Examples
open Buffalo

-- "buffalo" (bison)
#check (NP.n .buffalo : NP .pl)

-- "Buffalo buffalo" (bison from Buffalo)
#check (NP.pnN .buffalo .buffalo : NP .pl)

-- "Buffalo" (the city, singular)
#check (NP.pn .city .buffalo : NP .sg)

-- the city is never plural
#check_failure (NP.pn .buffalo : NP .pl)

-- bare "buffalo" is never singular
#check_failure (NP.n .buffalo : NP .sg)

-- "buffalo [buffalo buffalo]" = bison [that bison bully] = plural
#check (NP.rc (.n .buffalo) (.mk (.n .buffalo) .buffalo) : NP .pl)

-- "Buffalo [Buffalo buffalo buffalo]" = the city [that Bufffalo bison bully] = singular
#check (NP.rc (.pn .city .buffalo) (.mk (.pnN .buffalo .buffalo) .buffalo) : NP .sg)

-- "buffalo [buffalo buffalo] [buffalo buffalo]" = stacked relatives keep the index
#check (NP.rc (.rc (.n .buffalo) (.mk (.n .buffalo) .buffalo))
              (.mk (.n .buffalo) .buffalo) : NP .pl)

-- plural head cant yield a singular NP
#check_failure (NP.rc (.n .buffalo) (.mk (.n .buffalo) .buffalo) : NP .sg)

-- "[that] buffalo buffalo" = [that] bison bully
#check (RC.mk (.n .buffalo) .buffalo)

-- "[that] Buffalo buffalo buffalo" = [that] Buffalo bison bully
#check (RC.mk (.pnN .buffalo .buffalo) .buffalo)

-- "[that] Buffalo buffalo" = [that] the city bully
#check_failure (RC.mk (.pn .buffalo) .buffalo)

import Buffalo.Grammar

namespace Buffalo

def Sym.all : List Sym :=
  [PN, N, V, .np .sg, .np .pl, .rc, .vp, .s]

theorem Sym.mem_all (sym : Sym) : sym ∈ Sym.all := by
  rcases sym with (_ | _ | _) | (_ | _) | _ | _ | _ <;> simp [Sym.all]

def Rule.all : (sym : Sym) -> List ((syms : List Sym) × Rule sym syms)
  | .word _ => []
  | .np .sg => [⟨_, .city⟩, ⟨_, .relative⟩]
  | .np .pl => [⟨_, .bison⟩, ⟨_, .people⟩, ⟨_, .buffaloBison⟩, ⟨_, .relative⟩]
  | .rc     => [⟨_, .clause⟩]
  | .vp     => [⟨_, .intrans⟩, ⟨_, .trans (k := .sg)⟩, ⟨_, .trans (k := .pl)⟩]
  | .s      => [⟨_, .imp⟩, ⟨_, .decl⟩]

theorem Rule.mem_all {sym : Sym} {syms : List Sym} (rule : Rule sym syms) :
    ⟨syms, rule⟩ ∈ Rule.all sym := by
  cases rule <;> (try rename_i k; cases k) <;> simp [Rule.all]

structure Node where
  sym    : Sym
  length : Nat
  deriving Repr, DecidableEq, Inhabited

mutual
  def Tree.length {sym : Sym} : Tree sym -> Nat
    | .word _       => 1
    | .node _ parts => parts.length

  def Parts.length {syms : List Sym} : Parts syms -> Nat
    | .nil            => 0
    | .cons head tail => head.length + tail.length
end

def Parts.nodes {syms : List Sym} : Parts syms -> List Node
  | .nil                         => []
  | .cons (sym := sym) head tail => ⟨sym, head.length⟩ :: tail.nodes

structure Step where
  node  : Node
  parts : List Node
  deriving Repr, DecidableEq, Inhabited

mutual
  def Tree.steps {sym : Sym} : Tree sym -> List Step
    | .word w       => [⟨⟨.word w, 1⟩, []⟩]
    | .node _ parts => ⟨⟨sym, parts.length⟩, parts.nodes⟩ :: parts.steps

  def Parts.steps {syms : List Sym} : Parts syms -> List Step
    | .nil            => []
    | .cons head tail => head.steps ++ tail.steps
end

inductive Split : List Sym -> Type where
  | nil : Split []
  | cons {sym : Sym} {syms : List Sym} (length : Nat) (rest : Split syms) : Split (sym :: syms)

def Split.all : (syms : List Sym) -> Nat -> List (Split syms)
  | [], 0          => [.nil]
  | [], _          => []
  | _ :: rest, n   => (List.range n).flatMap fun i => (Split.all rest (n - (i + 1))).map (.cons (i + 1))

def Split.nodes {syms : List Sym} : Split syms -> List Node
  | .nil                           => []
  | .cons (sym := sym) length rest => ⟨sym, length⟩ :: rest.nodes

def Split.parts {syms : List Sym} (look : (node : Node) -> List (Tree node.sym)) :
    Split syms -> List (Parts syms)
  | .nil                           => [.nil]
  | .cons (sym := sym) length rest =>
    (look ⟨sym, length⟩).flatMap fun head => (rest.parts look).map (.cons head)

structure Algebra (F : Sym -> Type) where
  word : (w : Word) -> F (.word w)
  node : {sym : Sym} -> {syms : List Sym} ->
    ((node : Node) -> F node.sym) -> Rule sym syms -> Split syms -> F sym
  sum  : {sym : Sym} -> List (F sym) -> F sym

def Algebra.eval {F : Sym -> Type} (alg : Algebra F) (look : (node : Node) -> F node.sym) :
    (node : Node) -> F node.sym
  | ⟨.word w, 1⟩   => alg.word w
  | ⟨sym, length⟩ => alg.sum <| (Rule.all sym).flatMap fun ⟨syms, rule⟩ =>
    (Split.all syms length).map (alg.node look rule)

structure Entry (F : Sym -> Type) where
  node  : Node
  value : F node.sym

abbrev Chart (F : Sym -> Type) := List (Entry F)

def Chart.lookup {F : Sym -> Type} (alg : Algebra F) (chart : Chart F) (node : Node) : F node.sym :=
  (chart.findSome? fun e => if h : e.node = node then some (h ▸ e.value) else none).getD (alg.sum [])

def Chart.step {F : Sym -> Type} (alg : Algebra F) (chart : Chart F) (node : Node) : Chart F :=
  chart ++ [⟨node, alg.eval (chart.lookup alg) node⟩]

def nodes (n : Nat) : List Node :=
  (List.range n).flatMap fun i => Sym.all.map (⟨·, i + 1⟩)

def Chart.build {F : Sym -> Type} (alg : Algebra F) (n : Nat) : Chart F :=
  (nodes n).foldl (Chart.step alg) []

def counting : Algebra fun _ => Nat where
  word _ := 1
  node look _ split := (split.nodes.map look).foldl (· * ·) 1
  sum := List.sum

def listing : Algebra fun sym => List (Tree sym) where
  word w := [.word w]
  node look rule split := (split.parts look).map (.node rule)
  sum := List.flatten

def packing : Algebra fun _ => List (List Node) where
  word _ := [[]]
  node look _ split := if split.nodes.any fun p => (look p).isEmpty then [] else [split.nodes]
  sum := List.flatten

def count (n : Nat) : Nat :=
  (Chart.build counting n).lookup counting ⟨.s, n⟩

def sentences (n : Nat) : List (Tree .s) :=
  (Chart.build listing n).lookup listing ⟨.s, n⟩

structure Packed where
  node : Node
  alts : List (List Node)
  deriving Repr, DecidableEq, Inhabited

def forest (n : Nat) : List Packed :=
  (Chart.build packing n).foldr (init := []) fun e kept =>
    let wanted := e.node = ⟨.s, n⟩ || kept.any fun p => p.alts.any (·.contains e.node)
    if wanted && !e.value.isEmpty then kept ++ [⟨e.node, e.value⟩] else kept

end Buffalo

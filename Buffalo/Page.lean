import Lean.Data.Json
import Buffalo.Svg

namespace Buffalo.Page

open Lean (Json toJson)
open Svg (tag nodeKey stepKey)

structure Choice (α : Type) where
  key   : String
  title : String
  value : α

def spellings : List (Choice (Lex -> List String)) :=
  [ ⟨"literal", "Buffalo", Lex.literal⟩
  , ⟨"verbose", "Verbose", Lex.gloss⟩
  ]

def groupings : List (Choice (Sym -> List Chunk -> List Chunk)) :=
  [ ⟨"none", "None", Sym.flat⟩
  , ⟨"parens", "( )", Sym.parens⟩
  , ⟨"labels", "[NP ]", Sym.labelled⟩
  ]

def merge (pieces : List Piece) : List Piece :=
  pieces.foldr (init := []) fun piece merged =>
    match merged with
    | next :: rest =>
      if piece.sym.isNone || piece.sym = next.sym
      then { next with text := piece.text ++ next.text } :: rest
      else piece :: merged
    | [] => [piece]

def symIndex (sym : Sym) : Nat :=
  Sym.all.idxOf sym

def span (piece : Piece) : Json :=
  toJson (piece.sym.map symIndex, piece.text)

def texts {sym : Sym} (t : Tree sym) : Json :=
  Json.mkObj <| spellings.flatMap fun spelling => groupings.map fun grouping =>
    let style := { spell := spelling.value, group := grouping.value }
    (s!"{spelling.key}-{grouping.key}", toJson ((merge (t.pieces style)).map span))

def phrase {sym : Sym} (t : Tree sym) : Json :=
  Json.mkObj [("texts", texts t), ("steps", toJson (t.steps.map stepKey).eraseDups)]

def phrases (n : Nat) : Json :=
  Json.mkObj <| (Chart.build listing n).filterMap fun entry =>
    if entry.value.isEmpty then none
    else some (nodeKey entry.node, toJson (entry.value.map phrase))

def chooser (title key : String) (options : List (String × String)) : String :=
  tag "fieldset" [] <|
    tag "legend" [] title
      ++ String.join (options.map fun (value, body) =>
        tag "button" [("type", "button"), ("data-key", key), ("data-value", value)] body)

def lengths (n : Nat) : List String :=
  (List.range n).map fun i => s!"{i + 1}"

def controls (n : Nat) : String :=
  tag "header" [] <|
    tag "h1" [] "Buffalo forest"
      ++ chooser "Words" "words" ((lengths n).map fun i => (i, i))
      ++ chooser "Wording" "spell" (spellings.map fun c => (c.key, c.title))
      ++ chooser "Brackets" "group" (groupings.map fun c => (c.key, c.title))

def pictures (n : Nat) : String :=
  tag "div" [("class", "picture")] <| String.join <| (List.range n).map fun i =>
    tag "div" [("data-words", s!"{i + 1}")] (Svg.render (i + 1))

def panel : String :=
  tag "section" [("class", "panel"), ("aria-label", "Phrases")] <|
    tag "header" []
      (tag "button" [("type", "button"), ("class", "reset")] "Show all" ++ tag "h2" [] ++ tag "p" [])
      ++ tag "ol" []

def palette : String :=
  String.join <| Sym.all.map fun sym => s!".sym-{symIndex sym} \{ color: {Svg.color sym}; }\n"

def head : String :=
  "<meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
    ++ tag "title" [] "Buffalo forest"
    ++ tag "style" [] ((include_str "../web/forest.css") ++ palette)

def body (n : Nat) : String :=
  controls n
    ++ tag "main" [] (pictures n ++ panel)
    ++ tag "script" [("id", "phrases"), ("type", "application/json")] (phrases n).compress
    ++ tag "script" [] (include_str "../web/forest.js")

def render (n : Nat) : String :=
  let n := max n 1
  "<!doctype html>" ++ tag "html" [("lang", "en")] (tag "head" [] head ++ tag "body" [] (body n))

end Buffalo.Page

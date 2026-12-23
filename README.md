# Buffalo

A Lean 4 playground for the sentence “Buffalo buffalo Buffalo buffalo buffalo buffalo Buffalo buffalo.”

**[Try the interactive demo](https://gktgtrkmn.github.io/Buffalo/)** - explore the sentences and their structure in your browser.

“Buffalo” can mean the city, bison, or the verb “to bully.” Buffalo uses a typed grammar to explore how sequences of these words can form sentences. It can count interpretations, list them in clearer wording, and draw their structure.

## Getting started

With Lean's `elan` toolchain manager installed, run:

```sh
lake build
lake exe buffalo
```

Running without arguments shows the classic eight-word sentence in several styles.

## Commands

```sh
lake exe buffalo count 8           # Count grammatical interpretations
lake exe buffalo list 8            # List them using “bison” and “bully”
lake exe buffalo svg 8 > forest.svg
lake exe buffalo html 8 > forest.html
```

Open `forest.html` in a browser to explore sentence lengths from 1 to 8, switch wording and brackets, and select phrases to highlight their structure. The number refers to the original Buffalo words, before explanatory words are added.

Start with small numbers: listing interpretations and generating HTML can grow expensive quickly.

## Tests

```sh
lake test
```

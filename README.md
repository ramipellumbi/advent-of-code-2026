Learning Lean Lang through [Functional Programming in Lean](https://lean-lang.org/functional_programming_in_lean/) and decided to give it a try for advent of code this year. My only rule is no AI to write code and questions are to be answered via [the documentation](https://lean-lang.org/doc/reference/latest/) so excuse some of my inefficient maneuvering of lean :)

## Usage

See [Install — Lean Lang](https://lean-lang.org/install/) for installation instructions. The code assumes you are storing your inputs in a `.txt` file. For easy usage, store your inputs as `.txt` files in [`./inputs`](./inputs) labeled as `dayXX.txt`. Run a day on your inputs via

```lean
lake exe advent2026 [day]
```

You can also specify a path to your input via

```lean
lake exe advent2026 [day] [input-file]
```

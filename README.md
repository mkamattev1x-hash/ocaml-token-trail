# ocaml-token-trail

`ocaml-token-trail` is a small command-line tool that reads text, tokenizes it,
counts adjacent token transitions, and prints a tiny Markov-like next-token
table.

It uses only the OCaml standard library and can run directly through the OCaml
interpreter:

```sh
ocaml token_trail.ml [--top N] [FILE]
```

When `FILE` is omitted, input is read from stdin.

## Example

```sh
printf 'red fish blue fish. red fish swim.\n' | ocaml token_trail.ml --top 3
```

Output:

```text
.                -> red(1)
blue             -> fish(1)
fish             -> .(1), blue(1), swim(1)
red              -> fish(2)
swim             -> .(1)
```

## Token rules

- Words are lowercased.
- Letters, digits, apostrophes, and hyphens are kept inside word tokens.
- `.`, `!`, and `?` are normalized to a sentence-stop token: `.`.
- Other punctuation and whitespace separate tokens.

## Build

For a native executable, compile with:

```sh
ocamlc -o token_trail token_trail.ml
```

Then run:

```sh
./token_trail --top 5 sample.txt
```

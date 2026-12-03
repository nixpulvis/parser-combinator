# parser-combinator

A Racket framework for building parsers from combinators, with optional lexers
for grammars over tokens. It includes a tested JSON parser that is built with
the framework.

Read the [documentation](https://nixpulvis.com/parser-combinator/).

## Install

```sh
raco pkg install parser-combinator
```

## Parser Usage

```racket
#lang racket
(require parser-combinator/parse)

(define-parser GREETING
  (seq (lit "hello ") (alt (lit "world") (lit "racket"))))

(parse GREETING "hello world")
;=> '("hello " "world")
(apply string-append (parse GREETING "hello racket"))
;=> "hello racket"
```

The [Quick Start](https://nixpulvis.com/parser-combinator/quick.html) has a
longer example. The source of the JSON parser is a larger example.

## Lexer Usage

```racket
#lang racket
(require parser-combinator/parse parser-combinator/lex)

(define sum-lexer
  (lexer #:skip " "
         ['integer (pmap string->number (rx #px"\\d+"))]
         ['plus (lit "+")]))

(define-parser SUM
  (with-lexer sum-lexer
    (pmap (lambda (ns) (apply + ns))
          (sep+ (tok 'integer) (tok 'plus)))))

(parse SUM "1 + 2 + 3")
;=> 6
(tokens sum-lexer "1 + 2")
;=> (list (token 'integer 1 0 1) (token 'plus "+" 2 3) (token 'integer 2 4 5))
```

The lexer skips the spaces between tokens, so the grammar over the tokens never
mentions spaces. `with-lexer` puts the lexer and the grammar together into one
parser of text.

## JSON Usage

```racket
#lang racket
(require parser-combinator/json)

(string->json "[]")
;=> '()
(string->json "{}")
;=> '#hasheq()
(string->json "[1, {\"foo\": false}, 2]")
;=> '(1 #hasheq((foo . #f)) 2)
```

## Docs

To build the manual, you need `scribble-lib`, which provides `raco scribble`.
You also need `racket-doc`, which has the Racket docs that the manual links to.
The full Racket distribution includes both. If you have a minimal install,
install them first:

```sh
raco pkg install --auto --skip-installed scribble-lib racket-doc
```

Then build the manual into `_site/`:

```sh
scripts/doc.sh
```

## Tests

To run the tests, you need `compiler-lib`, which provides `raco test`, and
`rackunit-lib`. The full Racket distribution includes both. If you have a
minimal install, for example `minimal-racket` from Homebrew, install them first:

```sh
raco pkg install --auto --skip-installed compiler-lib rackunit-lib
```

Then run all of the tests:

```sh
raco test tests
```

The JSON tests also parse three real JSON files in `tests/fixtures`. They make
sure that `string->json` gives the same result as `string->jsexpr`, the JSON
parser of Racket. The files come from
[nativejson-benchmark](https://github.com/miloyip/nativejson-benchmark), under
its MIT license in `tests/fixtures/LICENSE`:

- `canada.json`: GeoJSON, mostly numbers
- `citm_catalog.json`: objects and short strings
- `twitter.json`: text outside ASCII

## Benchmarks

`scripts/bench.rkt` measures the time that `string->json` takes at git refs. It
compares the refs with each other and with the JSON parser of Racket. It
requires the [`benchmark`](https://pkgs.racket-lang.org/package/benchmark)
package, which this package does not depend on. The comment at the top of the
script describes its options.

```sh
raco pkg install --auto --skip-installed benchmark
scripts/bench.rkt
```

This plot compares `master` on 2026-11-28 with the JSON parser of Racket:

```sh
scripts/bench.rkt --racket --vs racket --plot assets/bench-racket-2026-11-28.svg
```

![string->json times relative to string->jsexpr](assets/bench-racket-2026-11-28.svg)

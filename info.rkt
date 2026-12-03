#lang info
(define collection "parser-combinator")
(define deps '("base"))
(define build-deps '("racket-doc"
                     "rackunit-lib"
                     "sandbox-lib"
                     "scribble-lib"))
(define scribblings '(("scribblings/parser-combinator.scrbl" (multi-page))))
; scripts/bench.rkt needs the benchmark package, but the library does
; not. So raco setup and raco test do not look in scripts/.
(define compile-omit-paths '("scripts"))
(define test-omit-paths '("scripts"))
(define pkg-desc "A framework for building parsers from combinators, with optional lexers.")
(define version "1.9.1")
(define pkg-authors '(nixpulvis))
(define license 'MIT)

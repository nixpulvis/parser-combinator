#lang scribble/manual

@(require "shared.rkt"
          (for-label racket/base
                     parser-combinator/parse
                     parser-combinator/lex))

@title{Parser Combinator}

@author{Nathan Lilienthal}

This package is a framework for building parsers from @emph{parser
combinators}. A parser combinator is a function that takes parsers and returns
a new parser. With this framework, a grammar is a set of plain definitions, one
for each non-terminal. A non-terminal is a named part of the grammar. Each
definition is a parser that you make from smaller parsers.

The package has three modules:
@itemlist[
 @item{@racketmodname[parser-combinator/parse], parsers and the combinators
 that build them}
 @item{@racketmodname[parser-combinator/lex], optional lexers, for grammars
 over tokens}
 @item{@racketmodname[parser-combinator/json], a JSON parser that is built with
 the other two}
]

@table-of-contents[]

@; -----------------------------------------------------------------------------
@section[#:tag "quick"]{Quick Start}

A @tech{Parser} turns a string into a @tech{Value}. You choose what that
@tech{Value} is. The functions that you give to @racket[pmap] make it from the
text that matched. So a grammar can compute the data that your program needs
while it parses.

The first example parses integers, for example @racket["0"], @racket["-7"],
and @racket["140"]. An integer is an optional minus sign and then one of two
forms. The first form is a single zero. The second form is a non-zero digit and
then any number of digits. @racket[ZERO] and @racket[NONZERO] use @racket[pmap]
to call @racket[string->number] on the text that they match. So your digit
parsers produce the value of each digit, not its text:

@examples[#:eval quick-eval #:label #f #:no-result
(require parser-combinator/parse)

(code:comment "Parser")
(code:comment "matches the digit 0 and produces its value")
(define-parser ZERO
  (pmap string->number (lit "0")))

(code:comment "Parser")
(code:comment "matches a digit 1 through 9 and produces its value")
(define-parser NONZERO
  (pmap string->number (rx #rx"[1-9]")))

(code:comment "Parser")
(code:comment "matches any digit and produces its value")
(define-parser DIGIT
  (alt ZERO NONZERO))
]

A natural number other than zero starts with a non-zero digit.
@racket[foldl] adds the digits after it, from left to right. If there is no
sign, @racket[opt] produces @racket['()]. If there is a minus sign,
@racket[INTEGER] negates the number:

@examples[#:eval quick-eval #:label #f #:no-result
(code:comment "Natural Natural -> Natural")
(code:comment "adds the digit d to the end of n")
(define (add-digit d n)
  (+ (* 10 n) d))

(code:comment "Parser")
(code:comment "matches a natural number and produces its value")
(define-parser NATURAL
  (alt ZERO
       (pmap (lambda (d ds) (foldl add-digit d ds))
             NONZERO
             (star DIGIT))))

(code:comment "Parser")
(code:comment "matches an integer and produces its value")
(define-parser INTEGER
  (pmap (lambda (sign n) (if (null? sign) n (- n)))
        (opt (lit "-"))
        NATURAL))
]

If you run your parser with @racket[parse], you get the integer:

@examples[#:eval quick-eval #:label #f
(parse INTEGER "0")
(parse INTEGER "-7")
(parse INTEGER "140")
]

If the input is not in the grammar, @racket[parse] raises an error:

@examples[#:eval quick-eval #:label #f
(eval:error (parse INTEGER "007"))
]

You can also parse in two stages. First, a @seclink["lex"]{lexer} splits the
text into tokens. A token is one unit of text, such as a number. Then a grammar
parses the tokens. The rules of a lexer are parsers too, so @racket[INTEGER] can
be a rule. This lexer skips the spaces between tokens, so the grammar over the
tokens never mentions spaces. Then @racket[with-lexer] puts the two stages
together into @racket[SUM]. @racket[SUM] parses text the same as any other
parser:

@examples[#:eval quick-eval #:label #f #:no-result
(require parser-combinator/lex)

(code:comment "Lexer")
(code:comment "splits a sum into integers and plus signs")
(define sum-lexer
  (lexer #:skip " "
         ['integer INTEGER]
         ['plus (lit "+")]))

(code:comment "Parser")
(code:comment "matches integers joined by plus signs")
(code:comment "and produces their sum")
(define-parser SUM
  (with-lexer sum-lexer
    (pmap (lambda (ns) (apply + ns))
          (sep+ (tok 'integer) (tok 'plus)))))
]

@examples[#:eval quick-eval #:label #f
(parse SUM "1 + -7 + 140")
(eval:error (parse SUM "1 + + 2"))
]

For a larger example, read the source of
@racketmodname[parser-combinator/json]. It makes its data in the same way.

@include-section["parse.scrbl"]
@include-section["lex.scrbl"]
@include-section["json.scrbl"]

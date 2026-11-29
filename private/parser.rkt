#lang racket/base

(provide (struct-out result)
         (struct-out matched)
         lexed?
         lexed-sources
         lexed-by
         lexed-after
         matched-as
         parser
         parser?
         parser-run
         parser-trace
         parser-expects
         run
         (struct-out start)
         start-of
         start-then
         start-or
         may-be-empty)

(require (for-syntax racket/base syntax/parse)
         "source.rkt")

; -------------------
; ----- Parsers -----
; -------------------

; What the library itself knows about a parser: its Run, which the
; `positions` module of parse.rkt shares with grammars, and its Trace,
; what it expects, and its Start, which stay in the library. A grammar
; never writes those. Each combinator works its own out from its parts.

; A Result is one of:
; - 'error
; - (result Value Input)
(struct result (value remaining) #:transparent)

; A Parser is an [Input -> Result]
; that matches a prefix of its Input's text. The Result's `remaining`
; is the rest of it, a String given a String, or else a Source of the
; rest of the text with the same lexer.

; A Match is one of:
; - 'error
; - (matched Value Natural)
; where the Natural is the position in the input just after the match.
; It's authentic, as a Source is, so that checking whether a Match is
; `lexed`, below, which every sequence does, is one comparison. Two are
; `equal?` when their Values and positions are, whether or not either
; is `lexed`.
(struct matched (value end) #:transparent #:authentic
  #:property prop:equal+hash
  (list (lambda (a b equal?)
          (and (equal? (matched-value a) (matched-value b))
               (equal? (matched-end a) (matched-end b))))
        (lambda (m hash) (hash (cons (matched-value m) (matched-end m))))
        (lambda (m hash) (hash (cons (matched-value m) (matched-end m))))))

; A Run is a [Source Natural -> Match]
; that matches the Source's text starting at the Natural position. It
; reads the Source and produces its Match, and that's all it does: a
; Run that fails says nothing of where or why. A failed parse is run
; again, by its parsers' Traces, in error.rkt, to find that out.

; A (lexed Value Natural [NEListof Source]) is a Match that ends where
; a `with-lexer` parser's does. What a lexer skips belongs to the Token
; after it, and the end of the text is one, so `parse` asks those
; parsers' Sources, outermost first, whether what follows the match is
; the end. A Match is one only while nothing is matched after that
; parser's match, so the Runs of the parsers that match one thing after
; another, `pmap`'s and `star`'s, pass it along with these.
;
; Only the library tells one from any other Match. A Run written by
; hand is given one by `run`, so it prints as the `matched` of its Value
; and position does, and is `equal?` to it.
(struct lexed matched (sources) #:sealed #:authentic
  #:property prop:custom-write
  (lambda (m port mode)
    (let ([plain (matched (matched-value m) (matched-end m))])
      (case mode
        [(#t) (write plain port)]
        [(#f) (display plain port)]
        [else (print plain port mode)]))))

; Source Match -> Match
; `m`, a match of the parser that `with-lexer` ran over `inner`, as a
; match that ends with it.
(define (lexed-by inner m)
  (lexed (matched-value m)
         (matched-end m)
         (cons inner (if (lexed? m) (lexed-sources m) '()))))

; (lexed-after tail i m j) : (or/c Match #f)
; The `lexed` Match that a sequence ends with, if any, once `m` is
; matched from position `i` to `j`, after one that ended with `tail`:
; `m`, if it's one, and otherwise `tail`, if `m` matched nothing. `tail`
; is only evaluated in that last case. So written one around another,
; for each parser of a sequence, as `steps` writes them in parse.rkt,
; they look at the sequence's last match alone, unless it matched
; nothing.
(define-syntax-rule (lexed-after tail i m j)
  (let ([m* m])
    (cond [(lexed? m*) m*]
          [(eq? j i) tail]
          [else #f])))

; (matched-as tail v i) : Match
; The Match of `v` that ends at position `i`, `lexed` as `tail` is,
; which is a `lexed` Match or #f.
(define-syntax-rule (matched-as tail v i)
  (let ([tail* tail] [v* v])
    (if tail*
        (lexed v* i (lexed-sources tail*))
        (matched v* i))))

; The combinators call each other's Runs with positions, so the input
; isn't copied while parsing. Applying a `parser` to its input runs it
; from position 0, and copies the rest of the text once, for the
; Result's `remaining`.
; A parser also has:
; - its Trace, or #f for one that fails only where it's run
; - the Labels of what it expects there, both from error.rkt
; - its Start, below
; - an optional name, a Symbol or #f, which is its `object-name`, so it
;   prints as #<procedure:name>
(struct parser (run trace expects [start #:mutable] name)
  #:name parser-struct
  #:constructor-name make-parser
  #:property prop:object-name 4
  #:property prop:procedure
  (lambda (self x)
    (let* ([in (new-source (or (object-name self) 'parser) x)]
           [m ((parser-run self) in 0)])
      (if (symbol? m)
          'error
          (result (matched-value m)
                  (let ([rest (substring (source-text in) (matched-end m))])
                    (if (string? x)
                        rest
                        (make-source rest (source-scanner in)))))))))

; (parser run) : Parser
; (parser run start) : Parser
; (parser run start name) : Parser
; Makes a parser with the Start #f, or the given one, which can be a
; thunk, and the name #f, or the given one. After those, #:trace gives
; its Trace, and #:expects its Labels. It's a macro so the struct is
; made where the Run is written, which Racket's compiler can see
; through. Made through a function instead, citm_catalog.json parses
; about 30% slower.
(define-syntax (parser stx)
  (syntax-parse stx
    [(_ run:expr
        (~optional st:expr #:defaults ([st #'#f]))
        (~optional name:expr #:defaults ([name #'#f]))
        (~alt (~optional (~seq #:trace trace:expr) #:defaults ([trace #'#f]))
              (~optional (~seq #:expects expects:expr) #:defaults ([expects #''()])))
        ...)
     #'(make-parser run trace expects st name)]))

; Parser Source Natural -> Match
; Runs `p` from position `i` of `in`.
(define (run p in i)
  ((parser-run p) in i))

; ------------------
; ----- Starts -----
; ------------------

; A Start says which characters, or which kinds of Token, a parser's
; matches can begin with, so `alt` can skip the alternatives that can't
; match the next character, or Token. It is one of:
; - #f, when it could be anything, or it isn't known
; - (start [Listof (or/c Char Symbol)] Boolean), when it can only be one
;   of the Chars, or a Token of one of the kinds, and, if the Boolean is
;   true, the parser can also match without consuming anything.
; So (start '() #t) is the Start of a parser that only matches nothing,
; like `emp`, and (start '() #f) of one that never matches.
(struct start (chars empty?))

; Parser -> Start
; The Start of `p`. That of a parser with a Run written by hand is #f.
; A grammar refers to parsers that aren't defined yet, so a combinator
; gives its Start as a thunk, which is called the first time the Start
; is needed and replaced by what it returns. While a Start is being
; worked out it's #f, so a grammar that refers to itself doesn't loop,
; and a Start worked out from it in the meantime keeps #f. That only
; turns `alt`'s dispatch off for that parser, so the tests check the
; JSON grammar's Starts.
; NOTE: Mutation gains 1.15x speed in the escapes bench, over keeping a
; thunk's Start in a promise made when the parser is.
(define (start-of p)
  (let ([st (parser-start p)])
    (if (procedure? st)
        (begin
          (set-parser-start! p #f)
          (let ([st (st)])
            (set-parser-start! p st)
            st))
        st)))

; The Starts of the combinators are made from their parsers' with
; these three.

; Start [-> Start] -> Start
; The Start of a parser with the Start `a`, followed by one whose Start
; `rest` returns. It begins like the first, and, if the first can match
; without consuming anything, like the second too. `rest` is only
; called in that case, so a sequence doesn't ask for the Starts of the
; parsers after the first one that must consume something.
(define (start-then a rest)
  (cond [(not a) #f]
        [(start-empty? a)
         (let ([b (rest)])
           (and b (start (append (start-chars a) (start-chars b))
                         (start-empty? b))))]
        [else a]))

; Start Start -> Start
; The Start of a choice between a parser with the Start `a` and one
; with the Start `b`, which begins like either.
(define (start-or a b)
  (and a b (start (append (start-chars a) (start-chars b))
                  (or (start-empty? a) (start-empty? b)))))

; Start -> Start
; The Start of a parser that begins like one with the Start `a`, or
; else matches without consuming anything.
(define (may-be-empty a)
  (and a (start (start-chars a) #t)))

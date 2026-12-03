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
         check-parsers
         (struct-out start)
         start-of
         start-then
         start-or
         may-be-empty)

(require "source.rkt")

; -------------------
; ----- Parsers -----
; -------------------

; This part has what a parser is: its Result, its Match, the parser
; struct, and its Start. The combinators in parse.rkt and lex.rkt make
; their parsers from these. This part has no combinators. A parser keeps
; its Trace and what it expects, but error.rkt defines and uses them.
; The `positions` module of parse.rkt gives the Run of a parser to a
; grammar. The Trace, what a parser expects, and its Start stay inside
; the library.

; A Result is one of:
; - 'error
; - (result Value Input)
(struct result (value remaining) #:transparent)

; A Parser is an [Input -> Result]
; that matches a prefix of the text of its Input. The `remaining` of the
; Result is the rest of the text. If the Input is a String, it is a
; String. If not, it is a Source of the rest of the text with the same
; lexer.

; A Match is one of:
; - 'error
; - (matched Value Natural)
; where the Natural is the position in the input after the match.
; It is authentic, as a Source is. So a check that a Match is `lexed`
; (see below) is one comparison, and each sequence does this check. Two
; Matches are `equal?` if their Values and positions are `equal?`. It
; does not matter if one of them is `lexed`.
(struct matched (value end) #:transparent #:authentic
  #:property prop:equal+hash
  (list (lambda (a b equal?)
          (and (equal? (matched-value a) (matched-value b))
               (equal? (matched-end a) (matched-end b))))
        (lambda (m hash) (hash (cons (matched-value m) (matched-end m))))
        (lambda (m hash) (hash (cons (matched-value m) (matched-end m))))))

; A Run is a [Source Natural -> Match]
; that matches the text of the Source from the Natural position. It
; reads the Source and produces its Match, and does nothing more. A Run
; that fails does not tell where or why it failed. To find that, the
; Traces of its parsers run a failed parse again, in error.rkt.

; A (lexed Value Natural [NEListof Source]) is a Match that ends where
; the match of a `with-lexer` parser ends. Text that a lexer skips is
; part of the Token after it, and the end of the text is a Token. So
; `parse` asks the Sources of those parsers, outermost first, if the
; end comes after the match. A Match stays `lexed` only while nothing
; matches after the match of that parser. So the Runs of `pmap` and
; `star`, which match one thing after another, pass it on with these.
;
; Only the library can tell a `lexed` Match from other Matches. `run`
; gives one to a Run that you write. So it prints as the `matched` of
; its Value and position, and is `equal?` to it.
(struct lexed matched (sources) #:sealed #:authentic
  #:property prop:custom-write
  (lambda (m port mode)
    (let ([plain (matched (matched-value m) (matched-end m))])
      (case mode
        [(#t) (write plain port)]
        [(#f) (display plain port)]
        [else (print plain port mode)]))))

; Source Match -> Match
; Returns `m`, a match of the parser that `with-lexer` ran over `inner`,
; as a match that ends with that parser.
(define (lexed-by inner m)
  (lexed (matched-value m)
         (matched-end m)
         (cons inner (if (lexed? m) (lexed-sources m) '()))))

; (lexed-after tail i m j) : (or/c Match #f)
; Returns the `lexed` Match that a sequence ends with, or #f if there is
; none. `m` matched from position `i` to `j`, after a match that ended
; with `tail`. If `m` is `lexed`, it returns `m`. If not, and `m`
; matched nothing, it returns `tail`. It evaluates `tail` only in that
; last case. `steps` in parse.rkt nests one of these for each parser of
; a sequence. So they look only at the last match of the sequence,
; unless that match matched nothing.
(define-syntax-rule (lexed-after tail i m j)
  (let ([m* m])
    (cond [(lexed? m*) m*]
          [(eq? j i) tail]
          [else #f])))

; (matched-as tail v i) : Match
; Returns the Match of `v` that ends at position `i`. It is `lexed` if
; `tail` is a `lexed` Match. `tail` is a `lexed` Match or #f.
(define-syntax-rule (matched-as tail v i)
  (let ([tail* tail] [v* v])
    (if tail*
        (lexed v* i (lexed-sources tail*))
        (matched v* i))))

; The combinators call the Runs of other combinators with positions.
; So the parse does not copy the input. If you apply a `parser` to its
; input, it runs from position 0. Then it copies the rest of the text
; one time, for the `remaining` of the Result.
; A parser also has:
; - its Trace, or #f for a parser that fails only where it is run
; - the Labels of what it expects there, both from error.rkt
; - its Start, below
; - an optional name, a Symbol or #f, which is its `object-name`. So
;   it prints as #<procedure:name>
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
; Makes a parser. Its Start is #f, or the given Start, which can be a
; thunk. Its name is #f, or the given name. After those, #:trace gives
; its Trace, or #:expects gives its Labels. It is a macro so that the
; struct is made where the Run is written. There, the Racket compiler
; can see through it. If a function makes the struct, citm_catalog.json
; parses approximately 30% slower.
(define-syntax parser
  (syntax-rules ()
    [(_ run st ... #:trace trace) (parser-of run trace '() st ...)]
    [(_ run st ... #:expects expects) (parser-of run #f expects st ...)]
    [(_ run st ...) (parser-of run #f '() st ...)]))

; (parser-of run trace expects) : Parser
; (parser-of run trace expects start) : Parser
; (parser-of run trace expects start name) : Parser
; Makes the struct for `parser`, with #f for a missing Start or name.
(define-syntax parser-of
  (syntax-rules ()
    [(_ run trace expects) (make-parser run trace expects #f #f)]
    [(_ run trace expects st) (make-parser run trace expects st #f)]
    [(_ run trace expects st name) (make-parser run trace expects st name)]))

; Parser Source Natural -> Match
; Runs `p` from position `i` of `in`.
(define (run p in i)
  ((parser-run p) in i))

; Symbol Any ... -> Void
; Raises an error for `who` unless each of `ps` is a Parser. So if a
; grammar uses something that is not a Parser, it fails when it is made,
; not when it runs.
(define (check-parsers who . ps)
  (for ([p (in-list ps)])
    (unless (parser? p)
      (raise-argument-error who "parser?" p))))

; ------------------
; ----- Starts -----
; ------------------

; A Start tells which characters, or which kinds of Token, the matches
; of a parser can begin with. So `alt` can skip the alternatives that
; cannot match the next character or Token. It is one of:
; - #f, when it can be anything, or it is not known
; - (start [Listof (or/c Char Symbol)] Boolean), when it can only be one
;   of the Chars, or a Token of one of the kinds. If the Boolean is
;   true, the parser can also match without consuming input.
; So (start '() #t) is the Start of a parser that only matches
; nothing, such as `emp`. (start '() #f) is the Start of a parser that
; never matches.
(struct start (chars empty?))

; Parser -> Start
; Returns the Start of `p`. If `p` has a Run that you write, its Start
; is #f. A grammar refers to parsers that are not defined yet. So a
; combinator gives its Start as a thunk. The first time that the Start
; is needed, it calls the thunk and keeps the result in place of it.
; While it makes a Start, the Start is #f. So a grammar that refers to
; itself does not loop. A Start made from it during that time stays #f.
; This only stops `alt` from selecting by Start for that parser. So
; the tests make sure that the Starts of the JSON grammar are correct.
; NOTE: Mutation makes the escapes bench 1.15x faster than keeping the
; Start of a thunk in a promise made with the parser.
(define (start-of p)
  (let ([st (parser-start p)])
    (if (procedure? st)
        (begin
          (set-parser-start! p #f)
          (let ([st (st)])
            (set-parser-start! p st)
            st))
        st)))

; These three procedures make the Starts of the combinators from the
; Starts of their parsers.

; Start [-> Start] -> Start
; Returns the Start of a parser with the Start `a`, followed by a parser
; whose Start `rest` returns. It begins like the first parser. If the
; first parser can match without consuming input, it can also begin
; like the second. It calls `rest` only in that case. So a sequence
; does not ask for the Starts of the parsers after the first parser
; that must consume input.
(define (start-then a rest)
  (cond [(not a) #f]
        [(start-empty? a)
         (let ([b (rest)])
           (and b (start (append (start-chars a) (start-chars b))
                         (start-empty? b))))]
        [else a]))

; Start Start -> Start
; Returns the Start of a choice between a parser with the Start `a` and
; a parser with the Start `b`. It can begin like either one.
(define (start-or a b)
  (and a b (start (append (start-chars a) (start-chars b))
                  (or (start-empty? a) (start-empty? b)))))

; Start -> Start
; Returns the Start of a parser that begins like a parser with the
; Start `a`, or matches without consuming input.
(define (may-be-empty a)
  (and a (start (start-chars a) #t)))

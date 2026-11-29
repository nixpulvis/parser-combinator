#lang racket/base

(provide (struct-out failure)
         failed
         trace
         trace-all
         trace-first
         trace-many
         trace-where
         trace-named
         trace-run
         run-noting
         note-failure!
         raise-parse-error
         raise-failure
         line+column)

(require (only-in racket/list remove-duplicates drop-right last)
         (only-in racket/string string-join)
         "source.rkt"
         "parser.rkt")

; ----------------------------
; ----- Explaining Errors -----
; ----------------------------

; A failed parse says what it found where it got furthest, what was
; expected there, and the named parser it was inside. A Run knows none
; of that: it matches or it doesn't. So a parse that failed is run
; again, from the start, by its parsers' Traces. A Trace matches what
; its parser's Run does, and also produces the Failure that got furthest
; on the way, made from its parsers' Failures. Only a failed parse pays
; for it, and a parse that matches is never traced.

; A Failure is one of:
; - #f, when nothing failed
; - (failure Natural Source [Listof Label] (or/c Symbol #f))
;   the furthest position a parser failed at, the Source it failed in,
;   the Labels of what was expected there, and the name of the innermost
;   named parser that the parse got there inside, or #f
(struct failure (at source expected inside))

; A Label is one of:
; - String, the written text of a `lit`, or a character of a `span`
; - Symbol, the kind of a Token, or the name of a named parser
; - `end-kind`, the end of the text

; A Trace is a [Source Natural -> (values Match Failure)]
; the Match of its parser's Run from the position, and the Failure that
; got furthest as it ran, whether it matched or not: `star` matches up
; to where its parser stops matching, and what stopped it is often
; what's wrong with the text. A Trace that doesn't match has a Failure.
; Its Match needn't be `lexed`, which `parse` has from the Run.

; Source Natural [Listof Label] -> (values 'error Failure)
; What a Trace produces for a parser that fails at position `i` of
; `in`, where it expected `labels`.
(define (failed in i labels)
  (values 'error (failure i in labels #f)))

; Failure Failure -> Failure
; Whichever got further, of `a` and then `b`. Where they got as far as
; each other, both were expected there, and the parse got there first
; as `a` did, so inside what `a` was. It's said as the Source inside the
; fewest lexers has it, since an inner lexer would skip what's there
; before saying what follows.
(define (further a b)
  (cond [(not a) b]
        [(not b) a]
        [(> (failure-at a) (failure-at b)) a]
        [(< (failure-at a) (failure-at b)) b]
        [else (failure (failure-at a)
                       (if (<= (source-depth (failure-source a))
                               (source-depth (failure-source b)))
                           (failure-source a)
                           (failure-source b))
                       (append (failure-expected a) (failure-expected b))
                       (failure-inside a))]))

; Parser Source Natural -> (values Match Failure)
; Traces `p` from position `i` of `in`. A parser with no Trace fails
; only where it's run, expecting what it says it expects.
(define (trace p in i)
  (let ([t (parser-trace p)])
    (if t
        (t in i)
        (let ([m (run p in i)])
          (if (symbol? m)
              (failed in i (parser-expects p))
              (values m #f))))))

; The Traces of the kernel's combinators, in parse.rkt, each of which
; matches as its Run does, without the Run's shortcuts. A combinator
; gives its parser one of these with its own parts, as a function of the
; Source and position that are left.

; (Value ... -> Value) [Listof Parser] Source Natural -> (values Match Failure)
; Of `pmap`, which matches all of `ps` in order.
(define (trace-all build ps in i)
  (let loop ([ps ps] [i i] [vs '()] [f #f])
    (if (null? ps)
        (values (matched (apply build (reverse vs)) i) f)
        (let*-values ([(m f2) (trace (car ps) in i)]
                      [(f) (further f f2)])
          (if (symbol? m)
              (values 'error f)
              (loop (cdr ps) (matched-end m) (cons (matched-value m) vs) f))))))

; [Listof Parser] Source Natural -> (values Match Failure)
; Of `alt`, which matches the first of `ps` to match. It tries them
; all, where the Run skips those that can't begin with what's next, so
; each says what it expected there.
(define (trace-first ps in i)
  (let loop ([ps ps] [f #f])
    (if (null? ps)
        (values 'error (or f (failure i in '() #f)))
        (let*-values ([(m f2) (trace (car ps) in i)]
                      [(f) (further f f2)])
          (if (symbol? m)
              (loop (cdr ps) f)
              (values m f))))))

; Parser Source Natural -> (values Match Failure)
; Of `star`, which matches `p` until it fails or consumes nothing. That
; last try's Failure is why it stopped.
(define (trace-many p in i)
  (let loop ([i i] [acc '()] [f #f])
    (let*-values ([(m f2) (trace p in i)]
                  [(f) (further f f2)])
      (if (and (matched? m) (> (matched-end m) i))
          (loop (matched-end m) (cons (matched-value m) acc) f)
          (values (matched (reverse acc) i) f)))))

; [Value -> Any] Parser Source Natural -> (values Match Failure)
; Of `where`, which fails where `p` began, where the Value it rejects
; is, and says nothing it expected.
(define (trace-where ok? p in i)
  (let-values ([(m f) (trace p in i)])
    (if (or (symbol? m) (ok? (matched-value m)))
        (values m f)
        (values 'error (further f (failure i in '() #f))))))

; Symbol Trace Source Natural -> (values Match Failure)
; Of a parser named `name`, whose own Trace is `t`. Where it failed
; furthest at the position it was run from, what was expected there is
; `name`, rather than what's inside it. Past that, the parse got there
; inside it, and it's the innermost such parser unless one inside it
; already is.
(define (trace-named name t in i)
  (let-values ([(m f) (t in i)])
    (values m (cond [(not f) #f]
                    [(= (failure-at f) i)
                     (failure i (failure-source f) (list name) #f)]
                    [else
                     (failure (failure-at f)
                              (failure-source f)
                              (failure-expected f)
                              (or (failure-inside f) name))]))))

; A Run written by hand, with the `positions` module of parse.rkt,
; produces only its Match, and what it does to get it can't be seen: it
; says where it found the text wrong with `fail`, and runs other parsers
; with that module's `run`. So that those can tell its Trace what they
; find, the Trace runs it over a Source with Notes.

; A Notes is a (boxof Failure)
; the Failure that got furthest of those noted while one Run written by
; hand is traced. It's the one thing a failed parse writes to as it's
; explained, and each lasts for one call of such a Run.

; (or/c Symbol #f) Run Source Natural -> (values Match Failure)
; Of a parser with the Run `r`, written by hand, named `name` if that's
; not #f. Where it fails, it fails where it was run, unless something it
; noted got further.
(define (trace-run name r in i)
  (if name
      (trace-named name (lambda (in i) (trace-run #f r in i)) in i)
      (let* ([notes (box #f)]
             [m (r (noting-source in notes) i)])
        (values m (if (symbol? m)
                      (further (unbox notes) (failure i in '() #f))
                      (unbox notes))))))

; Source Failure -> Void
; Notes `f` in the Notes of `in`.
(define (note! in f)
  (let ([notes (source-notes in)])
    (set-box! notes (further (unbox notes) f))))

; Source Natural -> Void
; Notes that a Run written by hand failed at position `i` of `in`, for
; `fail`. It does nothing unless that Run is being traced.
(define (note-failure! in i)
  (when (source-notes in)
    (note! in (failure i in '() #f))))

; Parser Source Natural -> Match
; Runs `p` from position `i` of `in`, for a Run written by hand. While
; that Run is being traced, it traces `p` instead, and notes its
; Failure.
(define (run-noting p in i)
  (if (source-notes in)
      (let-values ([(m f) (trace p in i)])
        (note! in f)
        m)
      (run p in i)))

; ----------------------------
; ----- Raising an Error -----
; ----------------------------

; Symbol Parser Source Match -> (raise exn:fail)
; Raises an error for `who`, for a parse of `in` with `p` whose Run
; produced `m`, which isn't a match of all of its text. It traces `p`
; to find where the parse got furthest. A match that leaves text
; expected the end where it ended, which is said as the first lexer
; that was asked what follows it has it: that of `in`, or if it has
; none, of the `with-lexer` parser the match ends with.
(define (raise-parse-error who p in m)
  (let-values ([(traced f) (trace p in 0)])
    (raise-failure
     who
     (further f (and (matched? m)
                     (failure (matched-end m)
                              (if (and (lexed? m) (eq? (source-scanner in) no-lexer))
                                  (car (lexed-sources m))
                                  in)
                              (list end-kind)
                              #f))))))

; Symbol Failure -> (raise exn:fail)
; Raises an error for `who`, saying what's where `f` failed: the Token
; there, or with no lexer, the text, by line and column, what was
; expected there, if it's known, and the named parser the parse was
; inside there, if any. Where no Token begins, it says where the lexer
; rule that got furthest got to, and that it was lexing that rule's
; kind, and nothing of the grammar, which has no part in what a Token
; is.
(define (raise-failure who f)
  (let*-values ([(s) (source-text (failure-source f))]
                [(kind at lexing) (found (failure-source f) (failure-at f))]
                [(line column) (line+column s at)])
    (error who "unexpected ~a at line ~a, column ~a~a~a~a"
           (cond [(eq? kind end-kind) "end of input"]
                 [(not kind) (format "text ~s" (substring s at (min (string-length s) (+ at 10))))]
                 [else kind])
           line column
           (if lexing (format "\n  lexing: ~a" lexing) "")
           (if (and (pair? (failure-expected f)) (not lexing))
               (format "\n  expected: ~a" (labels->string (failure-expected f)))
               "")
           (if (and (failure-inside f) (not lexing))
               (format "\n  in: ~a" (failure-inside f))
               ""))))

; Source Natural -> (values Kind Natural (or/c Symbol #f))
; What's after position `i` of `in`, and where: the Kind of the next
; Token, and where it begins, or with no lexer, the end of the text or
; #f, at `i`. Where no Token begins, the Scanner says which rule's kind
; it was lexing, and where that rule got to.
(define (found in i)
  (let ([s (source-text in)])
    (cond [(eq? (source-scanner in) no-lexer)
           (values (and (= i (string-length s)) end-kind) i #f)]
          [(peek in i)
           => (lambda (kind) (values kind (source-start in) #f))]
          [else
           (let-values ([(lexing at) ((source-scanner in) (source-chars in) (source-start in) #t)])
             (values (and (= at (string-length s)) end-kind) at lexing))])))

; [NEListof Label] -> String
; The Labels, as they read in an error: "a", "a or b", "a, b or c".
(define (labels->string labels)
  (let ([words (for/list ([l (in-list (remove-duplicates labels))])
                 (cond [(eq? l end-kind) "end of input"]
                       [(symbol? l) (symbol->string l)]
                       [else l]))])
    (if (null? (cdr words))
        (car words)
        (string-append (string-join (drop-right words 1) ", ")
                       " or "
                       (last words)))))

; String Natural -> (values Natural Natural)
; The line and column, both from 1, of position `i` in `s`. It's worked
; out only when it's needed, for an error message.
(define (line+column s i)
  (for/fold ([line 1] [column 1]) ([c (in-string s 0 i)])
    (if (char=? c #\newline)
        (values (add1 line) 1)
        (values line (add1 column)))))

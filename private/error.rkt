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
         fail
         run-noting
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

; A failed parse tells what it found at the furthest position that it
; got to. It also tells what was expected there, and the named parser
; that it was inside. A Run does not know these facts. It only matches
; or fails. So the Traces of its parsers run a failed parse again,
; from the start. A Trace matches what the Run of its parser matches.
; It also produces the Failure that got furthest during the run, made
; from the Failures of its parsers. Only a failed parse has this cost.
; A parse that matches is never traced.

; A Failure is one of:
; - #f, when nothing failed
; - (failure Natural Source [Listof Label] (or/c Symbol #f))
;   the furthest position where a parser failed, the Source that it
;   failed in, the Labels of what was expected there, and the name of
;   the innermost named parser that the parse was inside at that
;   position, or #f
(struct failure (at source expected inside))

; A Label is one of:
; - String, the written text of a `lit`, or a character of a `span`
; - Symbol, the kind of a Token, or the name of a named parser
; - `end-kind`, the end of the text

; A Trace is a [Source Natural -> (values Match Failure)]
; It produces the Match of the Run of its parser from the position. It
; also produces the Failure that got furthest during the run, if it
; matched or not. For example, `star` matches up to where its parser
; stops matching, and the cause of that stop is frequently the error in
; the text. A Trace that does not match has a Failure. Its Match does
; not have to be `lexed`, because `parse` gets that from the Run.

; Source Natural [Listof Label] -> (values 'error Failure)
; Returns what a Trace produces for a parser that fails at position `i`
; of `in`, where it expected `labels`.
(define (failed in i labels)
  (values 'error (failure i in labels #f)))

; Failure Failure -> Failure
; Returns the Failure that got further, `a` or `b`. If both got to the
; same position, both were expected there. The parse got there first as
; `a` did, so it was inside what `a` was inside. The Failure tells the
; position as the Source inside the fewest lexers sees it. This is
; because an inner lexer skips the text there before it tells what
; comes next.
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
; only where it is run, and expects what it says it expects.
(define (trace p in i)
  (let ([t (parser-trace p)])
    (if t
        (t in i)
        (let ([m (run p in i)])
          (if (symbol? m)
              (failed in i (parser-expects p))
              (values m #f))))))

; These are the Traces of the kernel combinators in parse.rkt. Each one
; matches as its Run does, without the shortcuts of the Run. A
; combinator gives its parser one of these with its own parts, as a
; function of the Source and the position.

; (Value ... -> Value) [Listof Parser] Source Natural -> (values Match Failure)
; The Trace of `pmap`, which matches all of `ps` in order.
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
; The Trace of `alt`, which matches the first of `ps` that matches. It
; tries all of them, also those that the Run skips because they cannot
; begin with what comes next. So each one tells what it expected there.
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
; The Trace of `star`, which matches `p` until `p` fails or consumes
; nothing. The Failure of that last try is the cause of the stop.
(define (trace-many p in i)
  (let loop ([i i] [acc '()] [f #f])
    (let*-values ([(m f2) (trace p in i)]
                  [(f) (further f f2)])
      (if (and (matched? m) (> (matched-end m) i))
          (loop (matched-end m) (cons (matched-value m) acc) f)
          (values (matched (reverse acc) i) f)))))

; [Value -> Any] Parser Source Natural -> (values Match Failure)
; The Trace of `where`. If `where` rejects the Value, it fails where `p`
; began, which is the position of that Value, and it expects nothing.
(define (trace-where ok? p in i)
  (let-values ([(m f) (trace p in i)])
    (if (or (symbol? m) (ok? (matched-value m)))
        (values m f)
        (values 'error (further f (failure i in '() #f))))))

; Symbol Trace Source Natural -> (values Match Failure)
; The Trace of a parser with the name `name`, whose own Trace is `t`. If
; it failed furthest at the position that it was run from, `name` is
; what was expected there, not its parts. If it failed further than
; that, the parse got there inside it. Then it is the innermost named
; parser, unless a named parser inside it is already the innermost.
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

; -------------------------------
; ----- Runs That You Write -----
; -------------------------------

; The `positions` module of parse.rkt lets you write a Run. The library
; cannot see how such a Run gets its Match. So the Run tells where it
; found an error in the text with `fail`. It runs other parsers with
; `run-noting`, which the module exports as `run`. While the Run is
; traced, its Trace runs it over a Source with Notes. So those parsers
; can tell its Trace what they find.

; A Notes is a (boxof Failure)
; the Failure that got furthest of those recorded while one Run that you
; write is traced. It is the one thing that a failed parse writes to
; while it is explained. Each Notes lasts for one call of such a Run.

; (or/c Symbol #f) Run Source Natural -> (values Match Failure)
; The Trace of a parser with the Run `r`, which you write. If `name` is
; not #f, the parser has that name. If it fails, it fails where it was
; run, unless a failure that it recorded got further.
(define (trace-run name r in i)
  (if name
      (trace-named name (lambda (in i) (trace-run #f r in i)) in i)
      (let* ([notes (box #f)]
             [m (r (noting-source in notes) i)])
        (values m (if (symbol? m)
                      (further (unbox notes) (failure i in '() #f))
                      (unbox notes))))))

; Source Failure -> Void
; Records `f` in the Notes of `in`.
(define (note! in f)
  (let ([notes (source-notes in)])
    (set-box! notes (further (unbox notes) f))))

; Input Natural -> 'error
; The `fail` of the `positions` module. Fails at position `i` of `in`.
; So if the parse fails and gets no further than `i`, the error shows
; that position. It records the Failure only while a Run that you write
; is traced. At other times, and for a String, it only returns 'error.
(define (fail in i)
  (unless (input? in)
    (raise-argument-error 'fail "input?" 0 in i))
  (check-position 'fail in i 1 in i)
  (when (and (source? in) (source-notes in))
    (note! in (failure i in '() #f)))
  'error)

; Parser Input Natural -> Match
; The `run` of the `positions` module. Runs `p` from position `i` of
; `in`, as the `run` of parser.rkt does. It also makes sure that its
; arguments are correct, and it takes any Input, not only a Source. So
; you can try a Run on a String directly. While a Run that you write is
; traced, it traces `p` and records its Failure.
(define (run-noting p in i)
  (unless (parser? p)
    (raise-argument-error 'run "parser?" 0 p in i))
  (let ([src (->source 'run in)])
    (check-position 'run src i 2 p in i)
    (if (source-notes src)
        (let-values ([(m f) (trace p src i)])
          (note! src f)
          m)
        (run p src i))))

; Symbol Input Any Natural Any ... -> Void
; Raises an error for `who` unless `i`, which is argument `n` of
; `args`, is a position in the text of `in`, or the position after
; its end.
(define (check-position who in i n . args)
  (unless (exact-nonnegative-integer? i)
    (apply raise-argument-error who "exact-nonnegative-integer?" n args))
  (let ([s (input-text in)])
    (unless (<= i (string-length s))
      (raise-range-error who "input" "" i s 0 (string-length s)))))

; ----------------------------
; ----- Raising an Error -----
; ----------------------------

; Symbol Parser Source Match -> (raise exn:fail)
; Raises an error for `who`, for a parse of `in` with `p`. The Run of
; `p` produced `m`, which is not a match of all of the text. It traces
; `p` to find the furthest position that the parse got to. If a match
; does not consume all of the text, it expected the end where it ended.
; The error tells that position as the first lexer asked about it sees
; it. That lexer is the lexer of `in`. If `in` has no lexer, it is the
; lexer of the `with-lexer` parser that the match ends with.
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
; Raises an error for `who` that tells what is at the position where `f`
; failed. That is the Token there, or the text if there is no lexer. It
; gives the position by line and column. It also tells what was
; expected there, if that is known. It also names the named parser that
; the parse was inside there, if there is one. If no Token begins there,
; it tells where the lexer rule that got furthest stopped. It also tells
; that it was lexing the kind of that rule. In that case, it tells
; nothing about the grammar, because the grammar does not decide what a
; Token is.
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
; Returns what is after position `i` of `in`, and where. That is the
; Kind of the next Token and where it begins. If there is no lexer, it
; is the end of the text or #f, at `i`. If no Token begins there, the
; Scanner tells the kind of the rule that it was lexing, and where that
; rule stopped.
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
; Returns the Labels as they read in an error. For example:
; "a", "a or b", "a, b or c".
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
; Returns the line and column, both from 1, of position `i` in `s`. It
; is calculated only when an error message needs it.
(define (line+column s i)
  (for/fold ([line 1] [column 1]) ([c (in-string s 0 i)])
    (if (char=? c #\newline)
        (values (add1 line) 1)
        (values line (add1 column)))))

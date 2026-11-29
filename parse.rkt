#lang racket

(provide parse
         input?
         (struct-out result)
         define-parser
         emp
         lit
         rx
         span
         skip
         pmap
         seq
         alt
         opt
         star
         plus
         where
         unwrap
         preceded
         terminated
         sep*
         sep+)

; ----------------------------------------
; ----- Context Free Grammar Library -----
; ----------------------------------------

; A Value is whatever a parser produces:
; - `emp` produces its Value, '() unless it's given one
; - `lit`, `rx` and `span` produce the matched String
; - `skip` produces '()
; - `pmap` produces whatever its function returns, given its parsers'
;   Values
; - `seq` produces the list of its parsers' Values
; - `alt` produces the Value of the parser that matched
; - `opt` produces its parser's Value, or its default if its parser
;   fails, '() unless it's given one
; - `star` and `plus` produce the list of their parser's Values
; - `where` produces its parser's Value, when its condition is met
; - `unwrap`, `preceded`, and `terminated` produce the Value of the
;   parser they don't skip
; - `sep*` and `sep+` produce the list of their parser's Values,
;   without the separators'

; The library is in four parts. This one has the combinators, and the
; rest are theirs to use:
; - private/source.rkt has Inputs, and the Tokens a lexer finds in one
; - private/parser.rkt has Parsers, their Matches, and their Starts
; - private/error.rkt has Traces, which say why a parse failed
; Each combinator below gives its parser a Run, which matches, and what
; a Run can't do by failing where it's run: a Trace, or what it expects.

; Parsers that match from a position in their input, rather than from
; the start of a copy of what's left of it. The combinators below are
; made this way. A parser written with these works with them without
; copying the input. Require them with
; (require (submod parser-combinator/parse positions)).
(module positions racket/base
  (provide (struct-out result)
           (struct-out matched)
           parser
           parser?
           (rename-out [run-input run])
           input-text
           fail)

  (require "private/source.rkt"
           (rename-in "private/parser.rkt" [parser parser-with-start])
           "private/error.rkt")

  ; Run -> Parser
  ; Run Name -> Parser
  ; Makes a parser from a Run written by hand, with the name #f, or the
  ; given one. Its Run reads the text with (input-text in), and passes
  ; `in` on to `run` as it is, so it works in a grammar over Tokens as
  ; well as one over characters. When it fails, it fails where it was
  ; run, unless it says where with `fail`, as the library's parsers do.
  ; Given a name, it's named in `parse`'s error when the parse fails
  ; inside it, as one made with `define-parser` is. `alt` always tries
  ; it, since it can't tell what such a parser begins with. Like
  ; `define-parser`, it calls nothing to make its parser.
  (define-syntax parser
    (syntax-rules ()
      [(_ run)
       (let ([r run])
         (parser-with-start r #:trace (lambda (in i) (trace-run #f r in i))))]
      [(_ run name)
       (let ([r run] [n name])
         (parser-with-start r #f n #:trace (lambda (in i) (trace-run n r in i))))]))

  ; Input Natural -> 'error
  ; Fails at position `i` of `in`, so that if the parse fails, and gets
  ; no further than `i`, its error is reported there. It only produces
  ; 'error, unless the failed parse is being explained, and a String has
  ; nowhere to note it.
  (define (fail in i)
    (unless (input? in)
      (raise-argument-error 'fail "input?" 0 in i))
    (check-position 'fail in i 1 in i)
    (when (source? in)
      (note-failure! in i))
    'error)

  ; Symbol Input Any Natural Any ... -> Void
  ; Raises an error for `who` unless `i`, its argument `n` of `args`, is
  ; a position in the text of `in`, or just past its end.
  (define (check-position who in i n . args)
    (unless (exact-nonnegative-integer? i)
      (apply raise-argument-error who "exact-nonnegative-integer?" n args))
    (let ([s (input-text in)])
      (unless (<= i (string-length s))
        (raise-range-error who "input" "" i s 0 (string-length s)))))

  ; Parser Input Natural -> Match
  ; Runs `p` from position `i` of `in`, as the library's `run` does, but
  ; checks its arguments, and takes any Input, not only a Source, so a
  ; Run can be tried on text directly. A Source is run over as it is, so
  ; while a Run that passes its own along is being explained, what `p`
  ; finds is noted.
  (define (run-input p in i)
    (unless (parser? p)
      (raise-argument-error 'run "parser?" 0 p in i))
    (let ([src (->source 'run in)])
      (check-position 'run src i 2 p in i)
      (run-noting p src i))))

(require "private/source.rkt"
         "private/parser.rkt"
         "private/error.rkt")

; Symbol Any ... -> Void
; Raises an error for `who` unless each of `ps` is a Parser, so a grammar
; that uses something else fails when it's made, not when it runs.
(define (check-parsers who . ps)
  (for ([p (in-list ps)])
    (unless (parser? p)
      (raise-argument-error who "parser?" p))))

; Parser Input -> Value
; The Value `p` produces from all of `x`. Otherwise it raises an error
; saying what it found where the parse got furthest: where a parser
; failed, or the match ended, whichever is furthest along. The error
; also says what was expected there, and the innermost named parser that
; the parse got there inside, which `p` is traced to find.
(define (parse p x)
  (check-parsers 'parse p)
  (let* ([in (new-source 'parse x)]
         [m (run p in 0)])
    (if (and (matched? m) (at-end? in m))
        (matched-value m)
        (raise-parse-error 'parse p in m))))

; Source Match -> Boolean
; Whether the match `m` ends the text of `in`. One that ends with a
; `with-lexer` parser's is asked of its lexer too, so what that lexer
; skips can end the text, as it can begin it.
(define (at-end? in m)
  (let ([i (matched-end m)])
    (or (ends-text? in i)
        (and (lexed? m)
             (for/or ([inner (in-list (lexed-sources m))])
               (ends-text? inner i))))))

; (once x expr)
; The value of the variable `x`, which is #f until this first sets it to
; the value of `expr`. A grammar refers to parsers that aren't defined
; yet, and to itself, so some work has to wait until the whole grammar
; exists: `define-parser` builds its body, and `alt` its table of which
; alternatives to try for each character. Both do it with this, the
; first time they run, and keep the result.
; NOTE: Setting a variable gains 1.05x to 1.1x speed in the canada.json
; bench, and 1.3x to 1.35x in the escapes bench, over forcing a promise
; on every run.
(define-syntax-rule (once x expr)
  (or x (begin (set! x expr) x)))

; (define-parser name body)
; Defines `name` as the parser `body`, built the first time it's needed.
; The parser is named `name`, so an error that says what was expected
; names it, rather than what's in it.
; NOTE: The definition makes functions, and calls none, so Racket's
; compiler can tell that defining a parser does nothing else. Where it
; can't tell, it checks every use a module makes of what it defines
; further down, such as a function a grammar is written with. With a
; call here, the escapes bench is 1.1x slower.
(define-syntax-rule (define-parser name body)
  (define name
    (let ([p #f]
          [build (lambda ()
                   (let ([q body])
                     (check-parsers 'name q)
                     q))])
      (parser (lambda (in i)
                (run (once p (build)) in i))
              (lambda ()
                (start-of (once p (build))))
              'name
              #:trace (lambda (in i)
                        (trace-named 'name
                                     (lambda (in i) (trace (once p (build)) in i))
                                     in i))))))

; The combinators from `emp` to `where` are the kernel. Each has its own
; Run, and the speed is all in these. The ones after `where` are made
; from the kernel's.

; -> Parser
; Value -> Parser
; Matches without consuming anything, producing `v`.
(define (emp [v '()])
  (parser
   (lambda (in i)
     (matched v i))
   (start '() #t)))

; String -> Parser
; Where it fails, it fails at the first character that isn't `str`'s.
(define (lit str)
  (let ([len (string-length str)]
        [labels (list (format "~s" str))])
    (parser
     (compare str (in i)
       (matched str (+ i len))
       (j) 'error)
     (if (= len 0)
         (start '() #t)
         (start (list (string-ref str 0)) #f))
     #:trace (compare str (in i)
               (values (matched str (+ i len)) #f)
               (j) (failed in j labels)))))

; (compare str (in i) same (j) differs) : [Source Natural -> Any]
; Makes a function that compares `str` with the text of `in` from
; position `i`, and evaluates `same` if all of `str` is there, or else
; `differs`, with `j` the position of the first character that isn't
; `str`'s. It makes `lit`'s Run, and its Trace, which says where that
; is.
(define-syntax-rule (compare str (in i) same (j) differs)
  (let ([len (string-length str)])
    (lambda (in i)
      (define s (source-text in))
      (let loop ([k 0])
        (cond [(= k len) same]
              [(and (< (+ i k) (string-length s))
                    (char=? (string-ref str k) (string-ref s (+ i k))))
               (loop (add1 k))]
              [else (let ([j (+ i k)]) differs)])))))

; Regexp -> Parser
; Matches `pattern` at the start of the input.
(define (rx pattern)
  (unless (regexp? pattern)
    (raise-argument-error 'rx "regexp?" pattern))
  (let ([anchored ((if (pregexp? pattern) pregexp regexp)
                   (string-append "^(?:" (object-name pattern) ")"))])
    (parser
     (lambda (in i)
       (define s (source-text in))
       (let ([m (regexp-match-positions anchored s i)])
         (if m
             (matched (substring s i (cdar m)) (cdar m))
             'error))))))

; (or/c [Char -> Any] String) -> Parser
; Matches the longest run of one or more characters that `ok?` accepts,
; or, given a String, that are in it. Unlike `rx`, it has no fixed cost
; per match, so it suits runs that are often short, like whitespace.
; Given a String, it expects one of its characters.
(define (span ok?)
  (parser
   (scan ok? (in s i j)
     (if (= j i)
         'error
         (matched (substring s i j) j)))
   (and (string? ok?) (start (string->list ok?) #f))
   #:expects (if (string? ok?)
                 (for/list ([c (in-string ok?)]) (format "~s" (string c)))
                 '())))

; (or/c [Char -> Any] String) -> Parser
; Like `span`, but matches zero or more characters, and produces '()
; rather than copying them, for text a grammar only skips over.
(define (skip ok?)
  (parser
   (scan ok? (in s i j)
     (matched '() j))
   (and (string? ok?) (start (string->list ok?) #t))))

; (scan ok? (in s i j) body) : Run
; Makes a Run that finds where the run of characters that `ok?` accepts,
; or that are in it, ends, from position `i` of the text `s` of `in`,
; and then evaluates `body` with that position as `j`. Given a String,
; its ASCII characters are looked up in a table. The loop is written out
; in each Run, not called, so a Run that skips nothing costs no more than
; a check.
(define-syntax-rule (scan ok? (in s i j) body)
  (if (string? ok?)
      (let-values ([(ascii others) (char-table ok?)])
        (lambda (in i)
          (define s (source-text in))
          (let ([j (let loop ([j i])
                     (if (< j (string-length s))
                         (let* ([c (string-ref s j)] [n (char->integer c)])
                           (if (if (< n 128) (vector-ref ascii n) (memv c others))
                               (loop (add1 j))
                               j))
                         j))])
            body)))
      (lambda (in i)
        (define s (source-text in))
        (let ([j (let loop ([j i])
                   (if (and (< j (string-length s)) (ok? (string-ref s j)))
                       (loop (add1 j))
                       j))])
          body))))

; String -> (values [Vectorof Boolean] [Listof Char])
; A table of which ASCII characters are in `str`, and its other
; characters.
(define (char-table str)
  (let ([cs (string->list str)])
    (values (build-vector 128 (lambda (n) (and (memv (integer->char n) cs) #t)))
            (filter (lambda (c) (>= (char->integer c) 128)) cs))))

; (Value ... -> Value) Parser Parser ... -> Parser
; Runs the parsers in order, each from where the last one's match ended,
; and produces `f` of their Values, one argument per parser, as `map`
; calls its function with one element per list. With one parser, it
; converts that parser's Value. Unless `f` accepts that many arguments,
; it raises an error when the parser is made, before any input is parsed.
(define (pmap f p . ps)
  (apply check-parsers 'pmap p ps)
  (let* ([ps (cons p ps)] [n (length ps)])
    (unless (and (procedure? f) (procedure-arity-includes? f n))
      (raise-argument-error 'pmap (format "(procedure-arity-includes/c ~a)" n) f))
    (parser (all-of f ps)
            (lambda () (seq-start ps))
            #:trace (lambda (in i) (trace-all f ps in i)))))

; [Listof Parser] -> Start
; A sequence can begin with what its first parser can, and, if that one
; can match without consuming anything, with what the next one can, and
; so on.
(define (seq-start ps)
  (if (null? ps)
      (start '() #t)
      (start-then (start-of (car ps))
                  (lambda () (seq-start (cdr ps))))))

; Natural
; The most parsers `all-of` writes a Run out for, with `steps`. Longer
; sequences use its loop. A written-out Run costs nothing to pick, since
; `all-of` picks it once, when the parser is made, but each one adds to
; the compiled code. Every sequence in the JSON grammar is shorter than
; that. The tests run every length up to 20, so they cover the loop as
; long as this stays below that.
(define-for-syntax written-out 6)

; (Value ... -> Value) [Listof Parser] -> Run
; Matches all of `ps`, in order, each from where the last one's match
; ended, and calls `build` with their Values. It fails if any of them
; does. Its Match ends with the `lexed` Match its parsers' end with, if
; any, which it keeps as `tail`.
;
; The loop at the end does this for any number of parsers, but it
; collects the Values in a list, then reverses it and applies `build` to
; it, which allocates a list for every match. Most sequences are short,
; so for up to `written-out` parsers `all-of` instead uses a Run written
; for that number. That Run keeps each Value in a variable of its own and
; calls `build` with them as plain arguments, so a match allocates no
; list.
(define (all-of build ps)
  (or (written-out-run build ps)
      (lambda (in i)
        (let loop ([ps ps] [i i] [vs '()] [tail #f])
          (if (null? ps)
              (matched-as tail (apply build (reverse vs)) i)
              (let ([m (run (car ps) in i)])
                (if (symbol? m)
                    'error
                    (let ([j (matched-end m)])
                      (loop (cdr ps)
                            j
                            (cons (matched-value m) vs)
                            (lexed-after tail i m j))))))))))

; (written-out-run build ps) : (or/c Run #f)
; The Run that `steps` writes out for as many parsers as `ps` has, or #f
; when it has more than `written-out`. It expands to a `match` with a
; case for each number of parsers from 1 to `written-out`, so for
; `written-out` 2 it's
;
;   (match ps
;     [(list p1) (lambda (in i) (steps in i #f build () (p1)))]
;     [(list p1 p2) (lambda (in i) (steps in i #f build () (p1 p2)))]
;     [_ #f])
(define-syntax (written-out-run stx)
  (syntax-case stx ()
    [(_ build ps)
     (with-syntax ([((p ...) ...)
                    (for/list ([n (in-range 1 (add1 written-out))])
                      (generate-temporaries (build-list n (lambda (k) 'p))))])
       #'(match ps
           [(list p ...)
            (lambda (in i)
              (steps in i #f build () (p ...)))]
           ...
           [_ #f]))]))

; (steps in i tail build (v ...) (p ...)) : Match
; Writes out the body of one of `all-of`'s Runs. It runs each `p` in
; order, the first from position `i` of `in`, and fails as soon as one
; does. Otherwise it calls `build` with the Values `v ...` followed by
; the Values of the `p`s, and ends where the last `p` ended, with
; `tail`, the `lexed` Match the `p`s so far end with, or #f. `all-of`
; starts it with no `v`s and no `tail`, and each step adds a `v`. For
; example, (steps in i #f build () (a b)) expands to
;
;   (let ([m (run a in i)])
;     (if (symbol? m)
;         'error
;         (let ([x (matched-value m)] [j (matched-end m)])
;           (let ([m2 (run b in j)])
;             (if (symbol? m2)
;                 'error
;                 (let ([x2 (matched-value m2)] [j2 (matched-end m2)])
;                   (matched-as (lexed-after (lexed-after #f i m j) j m2 j2)
;                               (build x x2)
;                               j2)))))))
;
; Each step's `x`, `j` and `m` are new variables, which `syntax-rules`
; keeps apart, so no step's Value hides an earlier one's. They're
; written `x2`, `j2` and `m2` above to show that. It's a macro only so
; the written-out Runs don't have to be written by hand.
(define-syntax steps
  (syntax-rules ()
    [(_ in i tail build (v ...) ())
     (matched-as tail (build v ...) i)]
    [(_ in i tail build (v ...) (p rest ...))
     (let ([m (run p in i)])
       (if (symbol? m)
           'error
           (let ([x (matched-value m)] [j (matched-end m)])
             (steps in j (lexed-after tail i m j) build (v ... x) (rest ...)))))]))

; Parser ... -> Parser
; Tries each parser in order, from the same position, and matches what
; the first one to match does. It skips the parsers whose Start says
; they can't match the next character, or the next Token, so when each
; alternative begins with its own, it runs only one of them.
(define (alt . ps)
  (apply check-parsers 'alt ps)
  (let ([choose #f])
    (parser
     (lambda (in i)
       (((once choose (chooser ps)) in i) in i))
     (lambda () (alt-start ps))
     #:trace (lambda (in i) (trace-first ps in i)))))

; [Listof Parser] -> [Source Natural -> Run]
; Picks the Run that tries just the parsers in `ps` that could match from
; position `i` of `in`. Whether it goes by the next character or the
; next Token is decided once, from the Starts: by the Token if any of
; `ps` begins with one, and otherwise by the character, whatever the
; Source's lexer, since parsers over characters match the same text
; either way.
(define (chooser ps)
  (let* ([sts (map start-of ps)]
         [firsts (remove-duplicates
                  (append-map (lambda (st) (if st (start-chars st) '())) sts))])
    (if (ormap symbol? firsts)
        (kind-chooser ps sts firsts)
        (char-chooser ps sts firsts))))

; [Listof Parser] [Listof Start] [Listof Char] -> [Source Natural -> Run]
; Picks by the next character. A Run for each ASCII character is kept in
; a vector, and for other characters in a hash.
(define (char-chooser ps sts chars)
  (let* (; [Maybe Char] -> Run
         [for-char
          (lambda (c)
            (first-of (for/list ([p (in-list ps)] [st (in-list sts)]
                                 #:when (or (not st)
                                            (start-empty? st)
                                            (and c (memv c (start-chars st)))))
                        p)))]
         [otherwise (for-char #f)]
         [ascii (for/vector #:length 128 ([n (in-range 128)])
                  (let ([c (integer->char n)])
                    (if (memv c chars) (for-char c) otherwise)))]
         [others (for/hasheqv ([c (in-list chars)]
                               #:unless (< (char->integer c) 128))
                   (values c (for-char c)))])
    (lambda (in i)
      (let ([s (source-text in)])
        (if (< i (string-length s))
            (let ([n (char->integer (string-ref s i))])
              (if (< n 128)
                  (vector-ref ascii n)
                  (hash-ref others (string-ref s i) (lambda () otherwise))))
            otherwise)))))

; [Listof Parser] [Listof Start] [Listof (or/c Char Symbol)] -> [Source Natural -> Run]
; Picks by the kind of the next Token, with a Run for each kind kept in
; an association list. A parser that begins with a character, like
; `lit`, can be mixed with Tokens. Whether it matches depends on the
; character there, not the Token, so it's always tried.
; NOTE: An `alt` has few kinds, and for the seven of JSON's values,
; `assq` is 2 to 3 times as fast as `hash-ref` of a `hasheq`.
(define (kind-chooser ps sts firsts)
  (let* (; [Maybe Symbol] -> Run
         [for-kind
          (lambda (k)
            (first-of (for/list ([p (in-list ps)] [st (in-list sts)]
                                 #:when (or (not st)
                                            (start-empty? st)
                                            (and k (memq k (start-chars st)))
                                            (ormap char? (start-chars st))))
                        p)))]
         [otherwise (for-kind #f)]
         [kinds (for/list ([k (in-list firsts)] #:when (symbol? k))
                  (cons k (for-kind k)))])
    (lambda (in i)
      (let ([chosen (assq (peek in i) kinds)])
        (if chosen (cdr chosen) otherwise)))))

; [Listof Parser] -> Run
; Matches what the first of `ps` to match does. With none, it fails, as
; `alt` does where no alternative can begin.
(define (first-of ps)
  (cond [(null? ps) (lambda (in i) 'error)]
        [(null? (cdr ps)) (parser-run (car ps))]
        [else (lambda (in i)
                (let loop ([ps ps])
                  (if (null? ps)
                      'error
                      (let ([m (run (car ps) in i)])
                        (if (symbol? m) (loop (cdr ps)) m)))))]))

; [Listof Parser] -> Start
; Alternatives can begin with what any of them can.
(define (alt-start ps)
  (for/fold ([st (start '() #f)]) ([p (in-list ps)])
    (start-or st (start-of p))))

; Parser -> Parser
; Stops when `p` fails, or matches without consuming input, which would
; otherwise repeat forever. The matches are collected in a loop, so a
; long repetition doesn't nest a parser call per match. Its Match ends
; with its last one, `tail`, so it's `lexed` if that is.
(define (star p)
  (check-parsers 'star p)
  (parser
   (lambda (in i)
     (let loop ([i i] [acc '()] [tail #f])
       (let ([m (run p in i)])
         (if (and (matched? m) (> (matched-end m) i))
             (loop (matched-end m) (cons (matched-value m) acc) m)
             (matched-as (and (lexed? tail) tail) (reverse acc) i)))))
   (lambda () (may-be-empty (start-of p)))
   #:trace (lambda (in i) (trace-many p in i))))

; [Value -> Any] Parser -> Parser
; Matches what `p` matches, but only when `ok?` accepts its Value.
(define (where ok? p)
  (check-parsers 'where p)
  (parser
   (lambda (in i)
     (let ([m (run p in i)])
       (if (and (matched? m) (not (ok? (matched-value m))))
           'error
           m)))
   (lambda () (start-of p))
   #:trace (lambda (in i) (trace-where ok? p in i))))

; The combinators below are made from the kernel's.

; Parser Parser ... -> Parser
; Runs the parsers in order, as `pmap` does, and produces the list of
; their Values.
(define (seq p . ps)
  (apply check-parsers 'seq p ps)
  (apply pmap list p ps))

; Parser -> Parser
; Parser Value -> Parser
; Matches what `p` matches, or else nothing, producing `default`.
(define (opt p [default '()])
  (check-parsers 'opt p)
  (alt p (emp default)))

; Parser -> Parser
(define (plus p)
  (check-parsers 'plus p)
  (pmap cons p (star p)))

; Parser Parser Parser -> Parser
(define (unwrap left body right)
  (check-parsers 'unwrap left body right)
  (pmap (lambda (l b r) b) left body right))

; Parser Parser -> Parser
; Matches `skipped` and then `p`, producing `p`'s Value.
(define (preceded skipped p)
  (check-parsers 'preceded skipped p)
  (pmap (lambda (_ v) v) skipped p))

; Parser Parser -> Parser
; Matches `p` and then `skipped`, producing `p`'s Value.
(define (terminated p skipped)
  (check-parsers 'terminated p skipped)
  (pmap (lambda (v _) v) p skipped))

; Parser Parser -> Parser
; Matches one or more `p`s with a `sep` between each, producing the
; list of the `p`s' Values.
(define (sep+ p sep)
  (check-parsers 'sep+ p sep)
  (pmap cons p (star (preceded sep p))))

; Parser Parser -> Parser
; Matches zero or more `p`s with a `sep` between each, as `sep+`
; does, or else nothing, producing '().
(define (sep* p sep)
  (check-parsers 'sep* p sep)
  (opt (sep+ p sep)))

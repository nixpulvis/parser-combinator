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

; A Value is what a parser produces:
; - `emp` produces its Value. If it is not given one, it produces '()
; - `lit`, `rx` and `span` produce the matched String
; - `skip` produces '()
; - `pmap` produces what its function returns when it gets the Values
;   of its parsers
; - `seq` produces the list of the Values of its parsers
; - `alt` produces the Value of the parser that matched
; - `opt` produces the Value of its parser. If its parser fails, it
;   produces its default, which is '() if it is not given one
; - `star` and `plus` produce the list of the Values of their parser
; - `where` produces the Value of its parser, if its condition is true
; - `unwrap`, `preceded`, and `terminated` produce the Value of the
;   parser that they do not drop
; - `sep*` and `sep+` produce the list of the Values of their parser,
;   without the Values of the separators

; The library has four parts. This part has the combinators. The other
; three parts are for the combinators to use:
; - private/source.rkt has Inputs, and the Tokens that a lexer finds in one
; - private/parser.rkt has Parsers, their Matches, and their Starts
; - private/error.rkt has Traces, which tell why a parse failed
; Each combinator below gives its parser a Run, which matches. A Run
; cannot tell why it fails. So the combinator also gives the parser a
; Trace, or a list of what it expects. If it gives only that list, the
; parser fails at the position where it was run.

; These parsers match from a position in their input. They do not match
; from the start of a copy of the rest of the input. The combinators
; below work this way. A parser that you write with these works with the
; combinators and does not copy the input. To use them, require
; (submod parser-combinator/parse positions).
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
  ; Makes a parser from a Run that you write. Its name is #f, or the
  ; given name. Its Run reads the text with (input-text in), and gives
  ; `in` to `run` with no change. So it works in a grammar over Tokens
  ; and in a grammar over characters. If it fails, it fails at the
  ; position where it was run, unless it gives the position with `fail`,
  ; as the parsers of the library do. If it has a name and the parse
  ; fails inside it, the error from `parse` names it, as for a parser
  ; made with `define-parser`. `alt` always tries it, because `alt`
  ; cannot tell which characters such a parser begins with. As with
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
  ; Fails at position `i` of `in`. So if the parse fails and gets no
  ; further than `i`, the error shows that position. It only produces
  ; 'error. The exception is when the failed parse is explained, and a
  ; String input has no place to record the failure.
  (define (fail in i)
    (unless (input? in)
      (raise-argument-error 'fail "input?" 0 in i))
    (check-position 'fail in i 1 in i)
    (when (source? in)
      (note-failure! in i))
    'error)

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

  ; Parser Input Natural -> Match
  ; Runs `p` from position `i` of `in`, as the `run` of the library
  ; does. But it also makes sure that its arguments are correct, and it
  ; takes any Input, not only a Source. So you can try a Run on text
  ; directly. It runs over a Source with no change. So while a Run
  ; that gives its own Source to it is explained, what `p` finds is
  ; recorded.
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
; Raises an error for `who` unless each of `ps` is a Parser. So if a
; grammar uses something that is not a Parser, it fails when it is made,
; not when it runs.
(define (check-parsers who . ps)
  (for ([p (in-list ps)])
    (unless (parser? p)
      (raise-argument-error who "parser?" p))))

; Parser Input -> Value
; Returns the Value that `p` produces from all of `x`. If `p` does not
; match all of `x`, it raises an error. The error tells what the parse
; found at the furthest position that it got to. That position is where
; a parser failed, or where the match ended, whichever is further. The
; error also tells what was expected there. It also names the innermost
; named parser that the parse was inside at that position. To find
; these facts, it traces `p`.
(define (parse p x)
  (check-parsers 'parse p)
  (let* ([in (new-source 'parse x)]
         [m (run p in 0)])
    (if (and (matched? m) (at-end? in m))
        (matched-value m)
        (raise-parse-error 'parse p in m))))

; Source Match -> Boolean
; Returns true if the match `m` ends the text of `in`. If the match
; ends with the match of a `with-lexer` parser, it also asks the lexer
; of that parser. So text that that lexer skips can end the text, as
; it can begin the text.
(define (at-end? in m)
  (let ([i (matched-end m)])
    (or (ends-text? in i)
        (and (lexed? m)
             (for/or ([inner (in-list (lexed-sources m))])
               (ends-text? inner i))))))

; (once x expr)
; Returns the value of the variable `x`. This value is #f until this
; form sets it to the value of `expr` for the first time. A grammar
; refers to parsers that are not defined yet, and to itself. So some
; work must wait until the full grammar exists. `define-parser` builds
; its body, and `alt` builds its table of the alternatives to try for
; each character. Both use this form the first time they run, and keep
; the result.
; NOTE: Setting a variable makes the canada.json bench 1.05x to 1.1x
; faster, and the escapes bench 1.3x to 1.35x faster, than forcing a
; promise on each run.
(define-syntax-rule (once x expr)
  (or x (begin (set! x expr) x)))

; (define-parser name body)
; Defines `name` as the parser `body`. The parser is built the first
; time that it is needed. The parser has the name `name`. So an
; error that tells what was expected names it, and not its parts.
; NOTE: The definition makes functions and calls none. So the Racket
; compiler can tell that the definition of a parser does nothing else.
; If the compiler cannot tell, it checks each use that a module makes of
; a later definition, such as a function that a grammar uses. If this
; form makes a call, the escapes bench is 1.1x slower.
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

; The combinators from `emp` to `where` are the kernel. Each one has its
; own Run, and these Runs control the speed. The combinators after
; `where` are made from the kernel combinators.

; -> Parser
; Value -> Parser
; Matches without consuming input, and produces `v`.
(define (emp [v '()])
  (parser
   (lambda (in i)
     (matched v i))
   (start '() #t)))

; String -> Parser
; If it fails, it fails at the first character that is not from `str`.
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
; position `i`. If all of `str` is there, it evaluates `same`. If not,
; it evaluates `differs`, with `j` as the position of the first
; character that is not from `str`. It makes the Run of `lit`, and its
; Trace, which gives that position.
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
; Matches the longest run of one or more characters that `ok?` accepts.
; If `ok?` is a String, it matches characters that are in the String.
; Unlike `rx`, it has no fixed cost for each match. So it is good for
; runs that are frequently short, such as whitespace. If `ok?` is a
; String, the parser expects one of its characters.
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
; and does not copy them. Use it for text that a grammar skips.
(define (skip ok?)
  (parser
   (scan ok? (in s i j)
     (matched '() j))
   (and (string? ok?) (start (string->list ok?) #t))))

; (scan ok? (in s i j) body) : Run
; Makes a Run that finds the end of the run of characters that `ok?`
; accepts, or that are in `ok?` if it is a String. It starts from
; position `i` of the text `s` of `in`. Then it evaluates `body` with
; that end position as `j`. If `ok?` is a String, the Run finds its
; ASCII characters in a table. Each Run contains the loop and does not
; call it. So a Run that skips no text costs no more than a check.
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
; Returns a table of the ASCII characters that are in `str`, and a list
; of the other characters of `str`.
(define (char-table str)
  (let ([cs (string->list str)])
    (values (build-vector 128 (lambda (n) (and (memv (integer->char n) cs) #t)))
            (filter (lambda (c) (>= (char->integer c) 128)) cs))))

; (Value ... -> Value) Parser Parser ... -> Parser
; Runs the parsers in order. Each parser starts where the match of the
; previous parser ended. It produces `f` applied to their Values, with
; one argument for each parser, as `map` calls its function with one
; element from each list. If there is one parser, it converts the Value
; of that parser. If `f` does not accept that number of arguments, it
; raises an error when the parser is made, before it parses any input.
(define (pmap f p . ps)
  (apply check-parsers 'pmap p ps)
  (let* ([ps (cons p ps)] [n (length ps)])
    (unless (and (procedure? f) (procedure-arity-includes? f n))
      (raise-argument-error 'pmap (format "(procedure-arity-includes/c ~a)" n) f))
    (parser (all-of f ps)
            (lambda () (seq-start ps))
            #:trace (lambda (in i) (trace-all f ps in i)))))

; [Listof Parser] -> Start
; A sequence can begin with what its first parser can begin with. If
; that parser can match without consuming input, the sequence can also
; begin with what the next parser can begin with, and so on.
(define (seq-start ps)
  (if (null? ps)
      (start '() #t)
      (start-then (start-of (car ps))
                  (lambda () (seq-start (cdr ps))))))

; Natural
; The largest number of parsers for which `all-of` writes out a Run with
; `steps`. Longer sequences use the loop. A written-out Run costs
; nothing to select, because `all-of` selects it one time, when the
; parser is made. But each one makes the compiled code larger. Each
; sequence in the JSON grammar is shorter than this number. The tests
; run each length up to 20. So they test the loop while this number
; stays less than 20.
(define-for-syntax written-out 6)

; (Value ... -> Value) [Listof Parser] -> Run
; Matches all of `ps` in order. Each parser starts where the match of
; the previous parser ended. Then it calls `build` with their Values. If
; one of them fails, it fails. Its Match ends with the `lexed` Match
; that its parsers end with, if there is one. It keeps that Match as
; `tail`.
;
; The loop at the end does this for any number of parsers. But it
; collects the Values in a list, reverses the list, and applies `build`
; to it. So it allocates a list for each match. Most sequences are
; short. So for up to `written-out` parsers, `all-of` uses a Run
; written for that number of parsers. That Run keeps each Value in its
; own variable and calls `build` with them as plain arguments. So a
; match allocates no list.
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
; Returns the Run that `steps` writes out for the number of parsers in
; `ps`. If `ps` has more than `written-out` parsers, it returns #f. It
; expands to a `match` with a case for each number of parsers from 1 to
; `written-out`. For example, if `written-out` is 2, it expands to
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
; Writes out the body of one of the Runs of `all-of`. It runs each `p`
; in order, the first from position `i` of `in`. If one `p` fails, it
; fails immediately. If not, it calls `build` with the Values `v ...`
; and then the Values of the `p`s. It ends where the last `p` ended. Its
; `tail` is the `lexed` Match that the `p`s until now end with, or #f.
; `all-of` starts it with no `v`s and no `tail`, and each step adds a
; `v`. For example, (steps in i #f build () (a b)) expands to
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
; The `x`, `j` and `m` of each step are new variables. `syntax-rules`
; keeps them separate. So the Value of a step does not hide the Value
; of an earlier step. Above, they have the names `x2`, `j2` and `m2` to
; show this. It is a macro only so that you do not write the
; written-out Runs by hand.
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
; the first parser that matches matches. It does not try a parser if its
; Start shows that it cannot match the next character or the next
; Token. So if each alternative begins with a different character or
; Token, it runs only one of them.
(define (alt . ps)
  (apply check-parsers 'alt ps)
  (let ([choose #f])
    (parser
     (lambda (in i)
       (((once choose (chooser ps)) in i) in i))
     (lambda () (alt-start ps))
     #:trace (lambda (in i) (trace-first ps in i)))))

; [Listof Parser] -> [Source Natural -> Run]
; Selects the Run that tries only the parsers in `ps` that can match
; from position `i` of `in`. It decides one time, from the Starts, to
; select by the next character or by the next Token. If one of `ps`
; begins with a Token, it selects by the Token. If not, it selects by
; the character, for any lexer of the Source. This is correct because
; parsers over characters match the same text in both cases.
(define (chooser ps)
  (let* ([sts (map start-of ps)]
         [firsts (remove-duplicates
                  (append-map (lambda (st) (if st (start-chars st) '())) sts))])
    (if (ormap symbol? firsts)
        (kind-chooser ps sts firsts)
        (char-chooser ps sts firsts))))

; [Listof Parser] [Listof Start] [Listof Char] -> [Source Natural -> Run]
; Selects by the next character. It keeps a Run for each ASCII character
; in a vector, and a Run for each other character in a hash.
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
; Selects by the kind of the next Token. It keeps a Run for each kind in
; an association list. You can mix a parser that begins with a
; character, such as `lit`, with Tokens. Whether it matches depends on
; the character at that position, not the Token. So it always tries
; that parser.
; NOTE: An `alt` has few kinds. For the seven kinds of JSON values,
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
; Matches what the first of `ps` that matches matches. If `ps` is empty,
; it fails, as `alt` does where no alternative can begin.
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
; A choice of alternatives can begin with what one of them can begin with.
(define (alt-start ps)
  (for/fold ([st (start '() #f)]) ([p (in-list ps)])
    (start-or st (start-of p))))

; Parser -> Parser
; Stops when `p` fails, or when `p` matches without consuming input,
; because then it repeats forever. It collects the matches in a loop.
; So a long repetition does not nest one parser call for each match.
; Its Match ends with its last Match, `tail`. So its Match is `lexed`
; if `tail` is `lexed`.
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
; Matches what `p` matches, but only if `ok?` accepts its Value.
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

; The combinators below are made from the kernel combinators.

; Parser Parser ... -> Parser
; Runs the parsers in order, as `pmap` does, and produces the list of
; their Values.
(define (seq p . ps)
  (apply check-parsers 'seq p ps)
  (apply pmap list p ps))

; Parser -> Parser
; Parser Value -> Parser
; Matches what `p` matches. If `p` fails, it matches nothing and
; produces `default`.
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
; Matches `skipped` and then `p`, and produces the Value of `p`.
(define (preceded skipped p)
  (check-parsers 'preceded skipped p)
  (pmap (lambda (_ v) v) skipped p))

; Parser Parser -> Parser
; Matches `p` and then `skipped`, and produces the Value of `p`.
(define (terminated p skipped)
  (check-parsers 'terminated p skipped)
  (pmap (lambda (v _) v) p skipped))

; Parser Parser -> Parser
; Matches one or more `p`s with a `sep` between each pair, and produces
; the list of the Values of the `p`s.
(define (sep+ p sep)
  (check-parsers 'sep+ p sep)
  (pmap cons p (star (preceded sep p))))

; Parser Parser -> Parser
; Matches zero or more `p`s with a `sep` between each pair, as `sep+`
; does. If there is no `p`, it matches nothing and produces '().
(define (sep* p sep)
  (check-parsers 'sep* p sep)
  (opt (sep+ p sep)))

#lang racket
(require rackunit)
(require "../parse.rkt")
; The private modules of the library have all that the positions module
; has, and also the Starts, which the tests check.
(require "../private/parser.rkt"
         (only-in "../private/source.rkt" input-text))
; The `parser` of the positions module takes a name where the private
; one takes a Start. Its `run` also takes a String.
(require (prefix-in positions: (only-in (submod "../parse.rkt" positions)
                                        parser
                                        run
                                        fail)))

; String ... -> [Exn -> Boolean]
; Whether the message of an exception is the `parts` joined together.
(define ((message-is . parts) e)
  (equal? (exn-message e) (apply string-append parts)))

; define-parser tests
(define builds 0)
(define-parser COUNTED
  (begin (set! builds (add1 builds))
         (lit "x")))
(check-equal? builds 0)
(check-equal? (list (COUNTED "xy") (COUNTED "x") (COUNTED "y") builds)
              (list (result "x" "y") (result "x" "") 'error 1))
(check-equal? (object-name COUNTED) 'COUNTED)
(check-equal? (format "~a" COUNTED) "#<procedure:COUNTED>")

; lit tests
(check-equal? ((lit "-") "-1.35")
              (result "-" "1.35"))
(check-equal? ((lit "-") "-")
              (result "-" ""))
(check-equal? ((lit "hi") "high")
              (result "hi" "gh"))
(check-equal? ((lit "") "")
              (result "" ""))
(check-equal? ((lit "") "walrus")
              (result "" "walrus"))
(check-equal? ((lit "-") "hi")
              'error)
(check-equal? ((lit "high") "hi")
              'error)
(check-equal? ((lit "high") "hippo")
              'error)

; rx tests
(check-equal? ((rx #rx"[a-c]+") "abcd")
              (result "abc" "d"))
(check-equal? ((rx #rx"[a-c]+") "dabc")
              'error)
(check-equal? ((rx #rx"a|b") "xb")
              'error)
(check-equal? ((rx #px"\\d+") "42x")
              (result "42" "x"))
(check-equal? ((rx #rx"a") "")
              'error)

; span tests
(check-equal? ((span char-alphabetic?) "abc123")
              (result "abc" "123"))
(check-equal? ((span char-alphabetic?) "abc")
              (result "abc" ""))
(check-equal? ((span char-numeric?) "abc")
              'error)
(check-equal? ((span char-numeric?) "")
              'error)
; If it gets a String, it matches the characters in it, also outside
; ASCII.
(check-equal? ((span "01") "0110 2")
              (result "0110" " 2"))
(check-equal? ((span "01") "2")
              'error)
(check-equal? ((span "aé") "aéab!")
              (result "aéa" "b!"))
(check-equal? ((seq (lit "x") (span char-numeric?)) "x42y")
              (result (list "x" "42") "y"))

; skip tests
(check-equal? ((skip " \t") " \t x")
              (result '() "x"))
(check-equal? ((skip " \t") "x")
              (result '() "x"))
(check-equal? ((skip " \t") "")
              (result '() ""))
(check-equal? ((skip char-numeric?) "42x")
              (result '() "x"))
(check-equal? ((seq (lit "[") (skip " ") (lit "]")) "[  ]")
              (result (list "[" '() "]") ""))
; skip matches what an optional span matches, with '() for its Value.
(for* ([ok? (list " \t" "aé" char-numeric?)]
       [str (list "" " " " \t x" "x \t" "aéab!" "42x" "x42" "é")])
  (check-equal? ((skip ok?) str)
                ((pmap (const '()) (opt (span ok?))) str)
                (format "skip ~s on ~s" ok? str)))

; alt tests
(check-equal? ((alt (lit "+") (lit "-")) "+123")
              (result "+" "123"))
(check-equal? ((alt (lit "+") (lit "-")) "-123")
              (result "-" "123"))
(check-equal? ((alt (lit "+") (alt (lit "-") (lit "."))) ".foo")
              (result "." "foo"))
(check-equal? ((alt (lit "hi") (lit "high")) "higher")
              (result "hi" "gher"))
(check-equal? ((alt (lit "+") (lit "-")) "007")
              'error)

(check-equal? ((alt (lit "+") (lit "-") (lit ".")) "-123")
              (result "-" "123"))
(check-equal? ((alt (lit "+") (lit "-") (lit ".")) "-+.")
              (result "-" "+."))
(check-equal? ((alt (lit "1") (lit "12") (lit "123")) "123")
              (result "1" "23"))
(check-equal? ((alt (lit "+") (lit "-") (lit ".")) "123")
              'error)
(check-equal? ((alt) "a")
              'error)
; alt tries alternatives that begin with the same character in order.
(check-equal? ((alt (lit "ab") (lit "ac")) "acd")
              (result "ac" "d"))
; If the Start of an alternative is not known, alt tries it for any
; character, in its place.
(check-equal? ((alt (rx #rx"[0-9]+") (lit "a")) "a")
              (result "a" ""))
(check-equal? ((alt (lit "1") (rx #rx"[0-9]+")) "12")
              (result "1" "2"))
(check-equal? ((alt (rx #rx"[0-9]+") (lit "1")) "12")
              (result "12" ""))
; alt tries an alternative that can match nothing for any character, and
; at the end.
(check-equal? ((alt (lit "a") (emp)) "b")
              (result '() "b"))
(check-equal? ((alt (lit "a") (opt (lit "b"))) "")
              (result '() ""))
(check-equal? ((alt (lit "a") (lit "b")) "")
              'error)
; alt runs only the alternatives that can match the next character.
(define tried '())
(define (spy-for name c)
  (parser (lambda (in i)
            (set! tried (cons name tried))
            (define s (input-text in))
            (if (and (< i (string-length s)) (char=? (string-ref s i) c))
                (matched name (add1 i))
                'error))
          (start (list c) #f)))
(define SPIED (alt (spy-for 'a #\a) (spy-for 'b #\b) (spy-for 'c #\c)))
(check-equal? (list (SPIED "c") (SPIED "b") (SPIED "x") tried)
              (list (result 'c "") (result 'b "") 'error '(b c)))
; alt matches the same text as a parser that tries each alternative in
; order, no matter which alternatives alt passes over. `in-order` has a
; Run written by hand, so it tries all of them.
(define (in-order . ps)
  (parser (lambda (in i)
            (let loop ([ps ps])
              (if (null? ps)
                  'error
                  (let ([m (run (car ps) in i)])
                    (if (symbol? m) (loop (cdr ps)) m)))))))
(for* ([ps (list (list (lit "a") (lit "ab") (lit "b"))
                 (list (lit "ab") (lit "a") (emp 0))
                 (list (opt (lit "x")) (lit "y"))
                 (list (rx #rx"[a-c]+") (lit "a") (span "cd"))
                 (list (seq (opt (lit "-")) (span "01")) (lit "-") (skip " "))
                 (list (star (lit "a")) (lit "b"))
                 (list (lit "é") (span "aé") (span char-numeric?))
                 (list (alt (lit "a") (lit "b")) (alt (lit "b") (lit "c")))
                 (list))]
       [str (list "" "a" "ab" "abc" "b" "c" "d" "x" "y" "-" "-01" "01"
                  " " " a" "é" "éa" "aé" "7" "zz")])
  (check-equal? ((apply alt ps) str)
                ((apply in-order ps) str)
                (format "alt on ~s" str)))
; A grammar that refers to itself.
(define-parser PARENS
  (alt (pmap (lambda (l inside r) (add1 inside))
             (lit "(") PARENS (lit ")"))
       (pmap (const 0) (emp))))
(check-equal? (PARENS "((()))!")
              (result 3 "!"))

; start tests
; Parser -> [Maybe (list [Listof Char] Boolean)]
(define (chars-of p)
  (let ([st (start-of p)])
    (and st (list (sort (remove-duplicates (start-chars st)) char<?)
                  (start-empty? st)))))
(check-equal? (chars-of (lit "ab")) (list (list #\a) #f))
(check-equal? (chars-of (lit "")) (list '() #t))
(check-equal? (chars-of (span "01")) (list (list #\0 #\1) #f))
(check-equal? (chars-of (span char-numeric?)) #f)
(check-equal? (chars-of (skip " \t")) (list (list #\tab #\space) #t))
(check-equal? (chars-of (skip char-numeric?)) #f)
; A parser with a Run written by hand has no Start. A parser after a
; `lit` does not need one.
(check-equal? (chars-of (parser (lambda (in i) 'error))) #f)
(check-equal? (chars-of (preceded (lit "u") (parser (lambda (in i) 'error))))
              (list (list #\u) #f))
(check-equal? (chars-of (rx #rx"a")) #f)
(check-equal? (chars-of (seq (opt (lit "-")) (lit "1") (lit "2")))
              (list (list #\- #\1) #f))
(check-equal? (chars-of (seq (opt (lit "-")) (star (lit "1"))))
              (list (list #\- #\1) #t))
; star and plus keep the Start of their parser, even if it can match
; nothing.
(check-equal? (chars-of (star (opt (lit "a")))) (list (list #\a) #t))
(check-equal? (chars-of (plus (opt (lit "a")))) (list (list #\a) #t))
(check-equal? (chars-of (alt (lit "a") (pmap string->symbol (lit "b"))))
              (list (list #\a #\b) #f))
(check-equal? (chars-of (alt (lit "a") (rx #rx"b"))) #f)
(check-equal? (chars-of (where even? (pmap string->number (lit "2"))))
              (list (list #\2) #f))
(check-equal? (chars-of PARENS) (list (list #\() #t))
; A Start that refers to itself is #f, not an error. Here it refers to
; itself through a grammar that can loop back without consuming input.
(define-parser LOOPS
  (alt (pmap list LOOPS (lit "x")) (lit "y")))
(check-equal? (chars-of LOOPS) #f)

; seq tests
(check-equal? ((seq (lit "-") (lit "+")) "-+...")
              (result (list "-" "+") "..."))
(check-equal? ((seq (lit "-")) "-+")
              (result (list "-") "+"))
(check-equal? ((seq (lit "-") (lit "+")) "+-...")
              'error)
(check-equal? ((seq (lit "-") (lit "+")) "--...")
              'error)
; Sequences of each length match the same way. The lengths go from one
; parser to more parsers than the longest Run that `all-of` writes out.
(define LETTERS (string->list "abcdefghijklmnopqrst"))
(for ([n (in-range 1 (add1 (length LETTERS)))])
  (let* ([cs (take LETTERS n)]
         [ps (for/list ([c (in-list cs)]) (lit (string c)))]
         [text (list->string cs)])
    (check-equal? ((apply seq ps) (string-append text "!"))
                  (result (map string cs) "!"))
    (check-equal? ((apply pmap string-append ps) text)
                  (result text ""))
    (check-equal? ((apply seq ps) (string-append (substring text 0 (sub1 n)) "?"))
                  'error)))
; The Value of a seq is one Value, like the Value of any other parser.
(define AB (seq (lit "a") (lit "b")))
(check-equal? ((seq AB (lit "c")) "abc")
              (result (list (list "a" "b") "c") ""))

; pmap tests
; With one parser, the function converts its Value.
(check-equal? ((pmap string->number (rx #px"\\d+")) "42!")
              (result 42 "!"))
(check-equal? ((pmap string->number (rx #px"\\d+")) "x")
              'error)
(check-equal? ((pmap length (star (lit "a"))) "aab")
              (result 2 "b"))
(check-equal? ((pmap identity AB) "abc")
              (result (list "a" "b") "c"))
; With more than one parser, it runs them in order, and gets one Value
; per parser.
(check-equal? ((pmap string-append (lit "-") (lit "+")) "-+...")
              (result "-+" "..."))
(check-equal? ((pmap (lambda (l m r) m) (lit "(") (lit "x") (lit ")")) "(x)!")
              (result "x" "!"))
(check-equal? ((pmap string-append (lit "-") (lit "+")) "+-...")
              'error)
; The arity of the function is checked when the parser is made.
(define (one a) a)
(define (two a b) a)
(check-exn (message-is "pmap: contract violation\n"
                       "  expected: (procedure-arity-includes/c 1)\n"
                       "  given: #<procedure:two>")
           (λ () (pmap two (lit "-"))))
(check-exn (message-is "pmap: contract violation\n"
                       "  expected: (procedure-arity-includes/c 1)\n"
                       "  given: 'a")
           (λ () (pmap 'a (lit "-"))))
(check-exn (message-is "pmap: contract violation\n"
                       "  expected: (procedure-arity-includes/c 3)\n"
                       "  given: #<procedure:two>")
           (λ () (pmap two (lit "-") (lit "+") (lit "."))))
(check-exn (message-is "pmap: contract violation\n"
                       "  expected: (procedure-arity-includes/c 2)\n"
                       "  given: #<procedure:one>")
           (λ () (pmap one (lit "-") (lit "+"))))

; opt tests
(check-equal? ((opt (lit "-")) "-123")
              (result "-" "123"))
(check-equal? ((opt (lit "-")) "123")
              (result '() "123"))
(check-equal? ((opt (lit "-")) "")
              (result '() ""))
; With a default, a failed match produces the default, and a match
; ignores it.
(check-equal? ((opt (lit "-") #f) "123")
              (result #f "123"))
(check-equal? ((opt (lit "-") #f) "-123")
              (result "-" "123"))

; where tests
(define NUMBER (pmap string->number (rx #px"\\d+")))
(check-equal? ((where even? NUMBER) "42!")
              (result 42 "!"))
(check-equal? ((where even? NUMBER) "41!")
              'error)
(check-equal? ((where even? NUMBER) "x")
              'error)
(check-equal? ((seq (lit "#") (where even? NUMBER)) "#42!")
              (result (list "#" 42) "!"))
(check-equal? ((seq (lit "#") (where even? NUMBER)) "#41!")
              'error)
(check-equal? ((alt (where (const #f) (lit "ab")) (lit "a")) "abc")
              (result "a" "bc"))

; emp tests
(check-equal? ((emp) "123")
              (result '() "123"))
(check-equal? ((emp) "")
              (result '() ""))
(check-equal? ((emp 0) "123")
              (result 0 "123"))

; plus tests
(check-equal? ((plus (lit "+")) "123")
              'error)
(check-equal? ((plus (lit "+")) "")
              'error)
(check-equal? ((plus (lit "+")) "+123")
              (result (list "+") "123"))
(check-equal? ((plus (lit "+")) "++123")
              (result (list "+" "+") "123"))

; star tests
(check-equal? ((star (lit "+")) "123")
              (result '() "123"))
(check-equal? ((star (lit "+")) "+123")
              (result (list "+") "123"))
(check-equal? ((star (lit "+")) "++123")
              (result (list "+" "+") "123"))
(check-equal? ((star (alt (lit "1") (lit "2"))) "123")
              (result (list "1" "2") "3"))
(check-equal? ((star (alt (lit "1") (lit "2"))) "12")
              (result (list "1" "2") ""))
(check-equal? ((star (seq (lit "a") (lit "b"))) "abab")
              (result (list (list "a" "b") (list "a" "b")) ""))
; star stops at a match that consumes nothing. It does not loop.
(check-equal? ((star (opt (lit "a"))) "aab")
              (result (list "a" "a") "b"))
(check-equal? ((star (rx #rx"a*")) "aab")
              (result (list "aa") "b"))
(check-equal? ((plus (opt (lit "a"))) "b")
              (result (list '()) "b"))
; star matches what its recursive definition matches: a `p` that
; consumes some input and then the rest, or else nothing.
(define (star-by-recursion p)
  (letrec ([consuming (parser
                       (lambda (in i)
                         (let ([m (run p in i)])
                           (if (and (matched? m) (> (matched-end m) i))
                               m
                               'error))))]
           [self (alt (pmap cons
                            consuming
                            (parser (lambda (in i) (run self in i))))
                      (emp))])
    self))
(for* ([p (list (lit "a")
                (alt (lit "a") (lit "bb"))
                (opt (lit "a"))
                (rx #rx"a*")
                (seq (lit "a") (opt (lit "b"))))]
       [str (list "" "a" "aaa" "aab" "abab" "aba" "abba" "b" "bbbb")])
  (check-equal? ((star p) str)
                ((star-by-recursion p) str)
                (format "star on ~s" str)))

; unwrap tests
(check-equal? ((unwrap (lit "+") (lit "!") (lit "+")) "+!+")
              (result "!" ""))
(check-equal? ((unwrap (lit "+") (lit "!") (lit "+")) "+!+++")
              (result "!" "++"))
(check-equal? ((unwrap (lit "+") (star (lit "!")) (lit "+")) "+!!+++")
              (result (list "!" "!") "++"))
(check-equal? ((unwrap (lit "+") (lit "!") (lit "+")) "+!-")
              'error)

; preceded and terminated tests
(check-equal? ((preceded (lit "$") (lit "4")) "$42")
              (result "4" "2"))
(check-equal? ((preceded (lit "$") (lit "4")) "4")
              'error)
(check-equal? ((preceded (lit "$") (lit "4")) "$5")
              'error)
(check-equal? ((terminated (lit "4") (lit "%")) "4%2")
              (result "4" "2"))
(check-equal? ((terminated (lit "4") (lit "%")) "4")
              'error)
(check-equal? ((terminated (lit "4") (lit "%")) "%")
              'error)

; sep* and sep+ tests
(check-equal? ((sep* (lit "a") (lit ",")) "a,a,ab")
              (result (list "a" "a" "a") "b"))
(check-equal? ((sep* (lit "a") (lit ",")) "b")
              (result '() "b"))
(check-equal? ((sep* (lit "a") (lit ",")) "")
              (result '() ""))
; A separator with no `p` after it is left in the input.
(check-equal? ((sep* (lit "a") (lit ",")) "a,a,")
              (result (list "a" "a") ","))
(check-equal? ((sep* (lit "a") (lit ",")) ",a")
              (result '() ",a"))
(check-equal? ((sep+ (lit "a") (lit ",")) "a,a")
              (result (list "a" "a") ""))
(check-equal? ((sep+ (lit "a") (lit ",")) "a")
              (result (list "a") ""))
(check-equal? ((sep+ (lit "a") (lit ",")) "b")
              'error)
(check-equal? ((sep+ (lit "a") (lit ",")) "")
              'error)
; sep* is opt of sep+, and sep+ is p then star of sep and p.
(for ([s (in-list '("" "a" "a,a" "a,a," ",a" "a;a" "aa,a"))])
  (check-equal? ((sep* (lit "a") (lit ",")) s)
                ((opt (sep+ (lit "a") (lit ","))) s))
  (check-equal? ((sep+ (lit "a") (lit ",")) s)
                ((pmap cons (lit "a") (star (preceded (lit ",") (lit "a")))) s)))

; The combinators make a parser, or `parser` makes one from a Run. If a
; combinator gets anything else, it says so when it is made.
(for ([make (list (λ (q) (seq (lit "a") q))
                  (λ (q) (alt q))
                  (λ (q) (star q))
                  (λ (q) (pmap values q))
                  (λ (q) (where values q))
                  (λ (q) (sep* q (lit ",")))
                  (λ (q) (unwrap (lit "(") q (lit ")"))))])
  (check-exn exn:fail:contract? (λ () (make (lambda (s) 'error)))))
(check-exn exn:fail:contract? (λ () (parse (lambda (s) 'error) "a")))
(define-parser NOT-A-PARSER "a")
(check-exn #rx"NOT-A-PARSER: contract violation" (λ () (parse NOT-A-PARSER "a")))

; positions tests
; Char-Predicate -> Parser
; matches one character that `ok?` accepts
(define (char-where ok?)
  (parser
   (lambda (in i)
     (define s (input-text in))
     (if (and (< i (string-length s)) (ok? (string-ref s i)))
         (matched (string (string-ref s i)) (add1 i))
         'error))))
(check-equal? ((char-where char-alphabetic?) "ab")
              (result "a" "b"))
(check-equal? ((char-where char-alphabetic?) "1")
              'error)
(check-equal? ((seq (lit "1") (star (char-where char-alphabetic?))) "1ab2")
              (result (list "1" (list "a" "b")) "2"))
(check-equal? (positions:run (lit "b") "ab" 1)
              (matched "b" 2))
(check-equal? (positions:run (lit "b") "ab" 0)
              'error)
(check-exn exn:fail:contract? (λ () (positions:run (lit "b") 'ab 0)))
(check-exn exn:fail:contract? (λ () (positions:run (lambda (s) 'error) "ab" 0)))
(check-exn exn:fail:contract? (λ () (positions:run (lit "b") "ab" -1)))
(check-exn exn:fail:contract? (λ () (positions:run (lit "b") "ab" 3)))
; A parser made with `parser` gets the text of the input itself, not a
; copy.
(define seen #f)
(define spy
  (parser (lambda (in i)
            (set! seen (cons (input-text in) i))
            (matched '() i))))
(define spied "ab!")
(check-equal? (begin ((seq (lit "ab") spy) spied)
                     (and (eq? (car seen) spied) (cdr seen)))
              2)
(check-equal? (object-name (positions:parser (lambda (in i) 'error) 'NAMED))
              'NAMED)
(check-equal? (object-name (positions:parser (lambda (in i) 'error))) #f)
; A Run written by hand fails where it was run, or where it says with
; `fail`. So a parse that fails there reports the error there.
(check-exn (message-is "parse: unexpected text \"c\" at line 1, column 3")
           (λ () (parse (seq (lit "ab") (positions:parser (lambda (in i) 'error)))
                        "abc")))
(check-exn (message-is "parse: unexpected text \"d\" at line 1, column 4")
           (λ () (parse (seq (lit "ab")
                             (positions:parser (lambda (in i) (positions:fail in (add1 i)))))
                        "abcd")))
(check-equal? (positions:fail "ab" 1) 'error)
(check-exn exn:fail:contract? (λ () (positions:fail 'ab 1)))
(check-exn exn:fail:contract? (λ () (positions:fail "ab" -1)))
(check-exn exn:fail:contract? (λ () (positions:fail "ab" 3)))

; parse tests
(check-equal? (parse (emp) "") '())
; A failed parse says what it found at its furthest point, by line and
; column. That point is where a parser failed, or where the match ended.
; The error also says what was expected there.
(check-exn (message-is "parse: unexpected text \"b\" at line 1, column 1\n"
                       "  expected: \"a\"")
           (λ () (parse (lit "a") "b")))
(check-exn (message-is "parse: unexpected text \"{}\" at line 1, column 1\n"
                       "  expected: end of input")
           (λ () (parse (emp) "{}")))
(check-exn (message-is "parse: unexpected text \"gh\" at line 1, column 3\n"
                       "  expected: end of input")
           (λ () (parse (lit "hi") "high")))
(check-exn (message-is "parse: unexpected text \"p\" at line 1, column 4\n"
                       "  expected: \"hello\"")
           (λ () (parse (lit "hello") "help")))
; where fails where its parser began, which is where the Value that it
; rejects is. It says nothing about what it expected.
(check-exn (message-is "parse: unexpected text \"300\" at line 1, column 3")
           (λ () (parse (seq (lit "x=") (where byte? (pmap string->number (rx #px"\\d+"))))
                        "x=300")))
(check-exn (message-is "parse: unexpected end of input at line 1, column 2\n"
                       "  expected: \"ab\"")
           (λ () (parse (lit "ab") "a")))
(check-exn (message-is "parse: unexpected text \"d\" at line 1, column 3\n"
                       "  expected: \"bc\"")
           (λ () (parse (seq (lit "a") (opt (lit "bc"))) "abd")))
(check-exn (message-is "parse: unexpected text \"c\" at line 2, column 1\n"
                       "  expected: \"b\"")
           (λ () (parse (seq (lit "a\n") (lit "b")) "a\nc")))
; alt says what the alternatives that it did not try can begin with.
(check-exn (message-is "parse: unexpected text \"x\" at line 1, column 2\n"
                       "  expected: \"b\" or \"c\"")
           (λ () (parse (seq (lit "a") (alt (lit "b") (lit "c"))) "ax")))
(check-exn (message-is "parse: unexpected text \"x\" at line 1, column 2\n"
                       "  expected: \"0\", \"1\" or end of input")
           (λ () (parse (seq (lit "a") (opt (span "01"))) "ax")))
(define-parser NESTED
  (star (unwrap (lit "(") NESTED (lit ")"))))
(check-exn (message-is "parse: unexpected end of input at line 1, column 4\n"
                       "  expected: \"(\" or \")\"\n"
                       "  in: NESTED")
           (λ () (parse NESTED "(()")))
; If a named parser can begin there, the error gives it as expected, not
; what is in it. A parser made with `parser` and a name is also named.
(define-parser DIGIT (alt (lit "0") (lit "1")))
(check-exn (message-is "parse: unexpected text \"x\" at line 1, column 2\n"
                       "  expected: DIGIT")
           (λ () (parse (seq (lit "a") DIGIT) "ax")))
(check-exn (message-is "parse: unexpected text \"b\" at line 1, column 2\n"
                       "  expected: NEVER")
           (λ () (parse (seq (lit "a") (positions:parser (lambda (in i) 'error) 'NEVER)) "ab")))

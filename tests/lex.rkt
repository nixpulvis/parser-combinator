#lang racket
(require rackunit
         "../parse.rkt"
         "../lex.rkt"
         "../json.rkt"
         (prefix-in grammar: (submod "../json.rkt" grammar))
         "../private/parser.rkt"
         (only-in "../private/source.rkt" input-text)
         (only-in "../private/error.rkt" line+column)
         (prefix-in positions: (only-in (submod "../parse.rkt" positions) parser run)))

; These tests use the lexer of json.rkt and its grammar over Tokens. They
; mix in its NUMBER and STRING as parsers over characters.

; line+column tests
(check-equal? (call-with-values (λ () (line+column "ab\ncd" 0)) list) '(1 1))
(check-equal? (call-with-values (λ () (line+column "ab\ncd" 2)) list) '(1 3))
(check-equal? (call-with-values (λ () (line+column "ab\ncd" 3)) list) '(2 1))

; tok tests
(define toks (json-lexer "[1, \"a\"]"))
(check-equal? (parse (seq (tok 'begin-array) (tok 'number) (tok 'value-separator)
                          (tok 'string) (tok 'end-array))
                     toks)
              '("[" 1 "," "a" "]"))
(check-equal? (parse (seq (tok 'begin-array) (tok 'number 1) (tok 'value-separator)
                          (tok 'string "a") (tok 'end-array))
                     toks)
              '("[" 1 "," "a" "]"))
(check-exn exn:fail? (λ () (parse (tok 'number 2) (json-lexer "1"))))
(check-exn exn:fail? (λ () (parse (tok 'number) (json-lexer "\"a\""))))
(check-exn exn:fail? (λ () (parse (tok 'number) (json-lexer ""))))
(check-exn #rx"unexpected value-separator" (λ () (parse (tok 'number) (json-lexer "1,"))))
; A Parser applied to Tokens leaves the rest of them.
(check-equal? (let ([r ((tok 'number) (json-lexer "1 2"))])
                (list (result-value r) (tokens json-lexer (input-text (result-remaining r)))))
              (list 1 (list (token 'number 2 1 2))))

; The lexer tries rules in order, and the first to match wins, not the
; longest. So the rule for a keyword splits an identifier that begins
; with it.
(define keyword-lexer
  (lexer #:skip (skip " ")
         ['if (lit "if")]
         ['ident (span "abcdefghijklmnopqrstuvwxyz")]))
(check-equal? (map token-kind (tokens keyword-lexer "if iffy x"))
              '(if if ident ident))
; To lex keywords as identifiers, and match them with the value of
; `tok`, prevents that.
(define ident-lexer
  (lexer #:skip " "
         ['ident (span "abcdefghijklmnopqrstuvwxyz")]))
(check-equal? (parse (seq (tok 'ident "if") (tok 'ident) (tok 'ident))
                     (ident-lexer "if iffy x"))
              '("if" "iffy" "x"))
; If its value is not the one there, the error says the expected value.
(check-exn #rx"^parse: unexpected ident at line 1, column 1\n  expected: ident \"if\"$"
           (λ () (parse (seq (tok 'ident "if") (tok 'ident))
                        (ident-lexer "iffy x"))))
; A kind is a symbol.
(check-exn exn:fail:contract? (λ () (tok "ident")))
(check-exn exn:fail:contract? (λ () (tok "ident" "if")))
; Any symbol can be a kind, also one that reads like the end of the text.
(define eof-lexer
  (lexer #:skip " "
         ['eof (lit "end")]
         ['ident (span "abcdefghijklmnopqrstuvwxyz")]))
(check-equal? (map token-kind (tokens eof-lexer "ab end")) '(ident eof))
(check-equal? (parse (seq (tok 'ident) (tok 'eof)) (eof-lexer "ab end")) '("ab" "end"))
(check-exn #rx"unexpected end of input at line 1, column 3"
           (λ () (parse (seq (tok 'ident) (tok 'eof)) (eof-lexer "ab"))))
; Without #:skip, a lexer skips nothing.
(define a-lexer (lexer ['a (lit "a")]))
(check-equal? (map token-kind (tokens a-lexer "aa")) '(a a))
(check-exn #rx"tokens: unexpected text \" a\" at line 1, column 2"
           (λ () (tokens a-lexer "a a")))
; The kind of a rule is a symbol, written as for `tok`.
(check-exn exn:fail:contract? (λ () (lexer ["a" (lit "a")])))

; The grammar never sees whitespace. So a lexer that also drops comments
; parses JSON with comments with the same grammar.
(define jsonc-lexer
  (lexer #:skip (star (alt (span " \t\n\r")
                           (seq (lit "//") (skip (λ (c) (not (char=? c #\newline)))))))
         ['begin-object (lit "{")]
         ['end-object (lit "}")]
         ['begin-array (lit "[")]
         ['end-array (lit "]")]
         ['value-separator (lit ",")]
         ['name-separator (lit ":")]
         ['null (pmap (const 'null) (lit "null"))]
         ['true (pmap (const #t) (lit "true"))]
         ['false (pmap (const #f) (lit "false"))]
         ['number NUMBER]
         ['string STRING]))
(check-equal? (parse grammar:VALUE (jsonc-lexer "// a list\n[1, // one\n 2]\n// done"))
              '(1 2))

; If the skip is a String, a lexer skips its characters, ASCII or not.
(define nbsp-lexer
  (lexer #:skip "  "
         ['comma (lit ",")]
         ['number (span "0123456789")]))
(check-equal? (map token-value (tokens nbsp-lexer " 1 ,  2 "))
              '("1" "," "2"))

; Mixing tests
; Character parsers work in a grammar over Tokens, from the same
; positions. They match only what is there. So unlike a Token, they do
; not skip whitespace before them.
(define ADDRESS (seq (tok 'ident) (lit "@") (tok 'ident)))
(check-equal? (parse ADDRESS (ident-lexer "a@b")) '("a" "@" "b"))
(check-equal? (parse ADDRESS (ident-lexer " a@ b ")) '("a" "@" "b"))
; The failure of a character parser counts toward the furthest point of
; the parse. So the error is there, at what comes next.
(check-exn #rx"unexpected text \"@b\" at line 1, column 3"
           (λ () (parse ADDRESS (ident-lexer "a @b"))))
; alt tries a character parser for any next Token, also where no Token
; begins.
(check-equal? (parse (star (alt (tok 'ident) (lit "#"))) (ident-lexer "a#b#"))
              '("a" "#" "b" "#"))
; The STRING of json.rkt is a character parser, so it also works over
; Tokens.
(check-equal? (parse (seq (tok 'ident) (lit ":") STRING) (ident-lexer "k:\"\\u0041\""))
              '("k" ":" "A"))
; So does a parser with a Run written by hand. It reads the text with
; input-text and passes its Input on to run, so Tokens work inside it.
(define (twice p)
  (parser (lambda (in i)
            (let ([m (run p in i)])
              (if (symbol? m)
                  'error
                  (let ([m2 (run p in (matched-end m))])
                    (if (symbol? m2)
                        'error
                        (matched (list (matched-value m) (matched-value m2))
                                 (matched-end m2)))))))))
(check-equal? (parse (twice (tok 'ident)) (ident-lexer " a  b ")) '("a" "b"))
(define AT-RUN
  (parser (lambda (in i)
            (let ([s (input-text in)])
              (if (and (< i (string-length s)) (char=? (string-ref s i) #\@))
                  (matched "@" (add1 i))
                  'error)))))
(check-equal? (parse (seq (tok 'ident) AT-RUN (tok 'ident)) (ident-lexer "a@b"))
              '("a" "@" "b"))
; If a grammar over Tokens gets a string, it raises an error.
(check-exn #rx"^tok: input was not made by a lexer$" (λ () (parse grammar:VALUE "null")))
(check-exn #rx"^tok: input was not made by a lexer$" (λ () ((tok 'ident) "a")))
; A lexer is a value that `lexer` made. Anything else is caught when it
; is used.
(check-exn exn:fail:contract? (λ () (with-lexer (λ (s) 'oops) (lit "a"))))
(check-exn exn:fail:contract? (λ () (tokens (λ (s) s) "a")))
(check-true (lexer? json-lexer))
; with-lexer goes the other way: a grammar over characters uses a
; grammar over Tokens for part of its text.
(define SETTING
  (seq (span "abcdefghijklmnopqrstuvwxyz") (lit "=") (with-lexer json-lexer grammar:VALUE)))
(check-equal? (parse SETTING "a=[1, {\"b\" : null} ]") '("a" "=" (1 #hasheq((b . null)))))
(check-exn exn:fail? (λ () (parse SETTING "a =[1]")))
; What its lexer skips belongs to the Token after it. So the whitespace
; after the match goes to the grammar around it.
(check-equal? (parse (seq SETTING (lit " ;")) "a=[1] ;") '(("a" "=" (1)) " ;"))
(check-exn #rx"unexpected text \" ;\" at line 1, column 6"
           (λ () (parse (seq SETTING (lit ";")) "a=[1] ;")))
; If the grammar around it fails at that whitespace, the error says what
; is there. It does not skip it as the lexer does to say what follows.
(define LIST (with-lexer json-lexer (sep+ grammar:VALUE (tok 'value-separator))))
(check-exn #rx"^parse: unexpected text \" ;\" at line 1, column 7\n"
           (λ () (parse (seq (lit "a=") LIST (lit ";")) "a=1, 2 ;")))
; This is also true for whitespace before the end of the text. So a
; grammar that ends each value with a newline takes the last one itself.
(check-equal? (parse (seq VALUE (lit "\n")) "1\n") '(1 "\n"))
(check-equal? (parse (star (terminated SETTING (lit "\n"))) "a=1\nb=[1,\n2]\n")
              '(("a" "=" 1) ("b" "=" (1 2))))
(check-exn #rx"^parse: unexpected text \" \" at line 1, column 7\n  expected: value-separator or \";\"$"
           (λ () (parse (seq (lit "a=") LIST (lit ";")) "a=1, 2 ")))
; For parse, the end of the text is a Token of the lexer whose parser
; matched last. So what that lexer skips can end the text, as it can
; begin it.
(check-equal? (parse SETTING "a=[1] \n") '("a" "=" (1)))
(check-equal? (parse LIST " 1, 2 ") '(1 2))
; This is not true after a match that ends with characters.
(check-exn #rx"^parse: unexpected text \" \" at line 1, column 3\n  expected: end of input$"
           (λ () (parse (seq VALUE (lit ";")) "1; ")))
; It is also not true after a match that is dropped. A match is dropped
; if what follows it fails, if `where` rejects it, or if a Run written by
; hand that ran it fails. Then characters match the text.
(check-exn #rx"^parse: unexpected text \" \" at line 1, column 2\n"
           (λ () (parse (alt (seq VALUE (lit "!")) (lit "1")) "1 ")))
(check-exn #rx"^parse: unexpected text \" \" at line 1, column 2\n"
           (λ () (parse (alt (where string? VALUE) (lit "1")) "1 ")))
(define VALUE-THEN-FAIL
  (positions:parser (lambda (in i) (run VALUE in i) 'error)))
(check-exn #rx"^parse: unexpected text \" \" at line 1, column 2\n"
           (λ () (parse (alt VALUE-THEN-FAIL (lit "1")) "1 ")))
(check-equal? (parse (seq VALUE (opt (lit "!"))) "1 ") '(1 ()))
(check-equal? (parse (alt (seq VALUE (lit "!")) VALUE) "1 ") 1)
(check-equal? (parse (seq VALUE (opt (seq (lit ",") VALUE (lit "!")))) "1 ") '(1 ()))
; If what follows such a match is not the end, the error says it as that
; lexer sees it.
(check-exn #rx"^parse: unexpected text \"x\" at line 1, column 6\n  expected: value-separator or end of input$"
           (λ () (parse LIST "1, 2 x")))
; If the parse got furthest in the grammar over Tokens, the error says
; it in Tokens.
(check-exn #rx"unexpected number at line 1, column 6"
           (λ () (parse SETTING "a=[1 2]")))
; Also, a grammar over Tokens can use the Tokens of another lexer.
(check-equal? (parse (seq (tok 'ident) (with-lexer json-lexer grammar:VALUE)) (ident-lexer "x [1, 2]"))
              '("x" (1 2)))
; The JSON VALUE brings json-lexer with it, so it works in any grammar.
(check-equal? (parse (seq (lit "a=") VALUE (lit ";")) "a= [1];") '("a=" (1) ";"))
(check-equal? (parse (seq (tok 'ident) VALUE) (ident-lexer "x [1]")) '("x" (1)))
; This is also true under repetition. A parser applied to its input
; leaves the whitespace after its match in what remains.
(check-equal? (parse (star VALUE) "1 2 3 ") '(1 2 3))
(check-equal? (result-remaining (VALUE "1 ")) " ")
; To a Run written by hand, the Match of such a parser is a `matched` like
; any other, to compare or to print.
(define VALUE-MATCH (positions:run VALUE "1 " 0))
(check-equal? VALUE-MATCH (matched 1 1))
(check-equal? (format "~v ~s ~a" VALUE-MATCH VALUE-MATCH VALUE-MATCH)
              (format "~v ~s ~a" (matched 1 1) (matched 1 1) (matched 1 1)))
; A Run that produces that Match unchanged ends with the match of that
; parser. So what its lexer skips can end the text.
(define VALUE-AS-IT-IS
  (positions:parser (lambda (in i) (positions:run VALUE in i))))
(check-equal? (parse VALUE-AS-IT-IS "1 ") 1)
; If a match ends before whitespace that the grammar around it does not
; take, the error says it as that grammar sees it.
(check-exn #rx"^parse: unexpected text \"  \" at line 1, column 1\n  expected: VALUE or end of input$"
           (λ () (parse (opt VALUE) "  ")))
; You can parse again what a lexer made. How far an earlier parse of it
; got does not count toward a later one.
(define parsed-twice (json-lexer "[1, 2]"))
(check-equal? (parse VALUE parsed-twice) '(1 2))
(check-exn #rx"^parse: unexpected begin-array at line 1, column 1\n  expected: number$"
           (λ () (parse (tok 'number) parsed-twice)))
(check-equal? (result-value ((tok 'begin-array) parsed-twice)) "[")
(check-exn #rx"^parse: unexpected begin-array at line 1, column 1\n  expected: number$"
           (λ () (parse (tok 'number) parsed-twice)))
; tokens takes a string.
(check-exn exn:fail:contract? (λ () (tokens json-lexer 5)))

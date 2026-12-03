#lang racket/base
(require (only-in racket/function const)
         "parse.rkt"
         "lex.rkt"
         (submod "parse.rkt" positions))

(provide string->json
         json-lexer
         VALUE
         NUMBER
         STRING
         ARRAY
         OBJECT
         PAIR)

; ----------------------
; ----- JSON Values -----
; ----------------------

; A JSON is one of:
; - 'null
; - Boolean
; - Number
; - String
; - JSONArray
; - JSONObject

; A JSONArray is a [Listof JSON]. It is an ordered collection of
; values.

; A JSONObject is an immutable [HashEqof Symbol JSON]. It maps each
; name to its value. If a name occurs more than one time, the last value
; wins. Racket's `json` library uses this shape for objects.

; String -> JSON
; A JSON text is a value with whitespace around it. Over the Source of
; `json-lexer`, the whitespace before the value belongs to its first
; Token. The whitespace after the value goes to the end of the text, and
; `parse` asks for the end of the text.
(define (string->json str)
  (parse VALUE (json-lexer str)))

; -------------------------------------
; ----- JSON Context Free Grammar -----
; -------------------------------------

; JSON parsing has two stages. First, `json-lexer` (the lexer at the end
; of this file) splits the text into Tokens. Then the grammar in the
; `grammar` submodule parses the Tokens. Only the lexer knows about
; whitespace, so the grammar never mentions it.
;
; VALUE, ARRAY, OBJECT and PAIR are that grammar, each with `json-lexer`
; around it. So each one takes a String or the Source that `json-lexer`
; makes. Each one also works in any other grammar, over characters or
; over the Tokens of another lexer. Like any Token, the first Token takes
; the whitespace before it. The whitespace after the last Token goes to
; the parser after it. For `parse`, that can be the end of the text.
;
; The parsers of the grammar have the same names as the parsers that
; this module provides. A parse error names the parsers that the parse
; was in. So the error uses only the names that the manual documents.
; The submodule is not part of the public API. Outside this module, only
; the tests use it.

(module grammar racket/base
  (require "parse.rkt"
           "lex.rkt")

  (provide VALUE
           ARRAY
           OBJECT
           PAIR)

  ; Parser
  ; Each kind of value begins with its own kind of Token. So `alt` runs
  ; only the parser for the kind of the next Token. It does not try each
  ; parser in turn.
  (define-parser VALUE
    (alt (tok 'null)
         (tok 'true)
         (tok 'false)
         (tok 'number)
         (tok 'string)
         ARRAY
         OBJECT))

  ; Parser
  (define-parser ARRAY
    (unwrap (tok 'begin-array)
            (sep* VALUE (tok 'value-separator))
            (tok 'end-array)))

  ; Parser
  (define-parser OBJECT
    (pmap (lambda (open pairs close)
            (for/hasheq ([pair (in-list pairs)])
              (values (car pair) (cdr pair))))
          (tok 'begin-object)
          (sep* PAIR (tok 'value-separator))
          (tok 'end-object)))

  ; Parser
  (define-parser PAIR
    (pmap (lambda (name separator value)
            (cons (string->symbol name) value))
          (tok 'string)
          (tok 'name-separator)
          VALUE)))

(require (prefix-in grammar: (submod "." grammar)))

(define-parser VALUE (with-lexer json-lexer grammar:VALUE))
(define-parser ARRAY (with-lexer json-lexer grammar:ARRAY))
(define-parser OBJECT (with-lexer json-lexer grammar:OBJECT))
(define-parser PAIR (with-lexer json-lexer grammar:PAIR))

; -------------------------------
; ----- Numbers and Strings -----
; -------------------------------

; The lexer rules for numbers and strings, written over characters.

; Parser
; The value is the exact number that the text names: the integer and
; fraction digits as one integer, scaled by a power of 10. To build that
; power exactly takes time and memory in proportion to the scale. So
; without a cap, a short text like 1e1000000000 can use all the memory.
; Past `exact-scale`, the value is the nearest float, as `string->jsexpr`
; gives. RFC 8259 section 6 permits this.
(define-parser NUMBER
  (pmap (lambda (sign int frac exponent)
          (let ([digits (string-append int frac)]
                [scale (- exponent (string-length frac))])
            (if (<= (abs scale) exact-scale)
                (let ([n (* (digits->natural digits) (expt 10 scale))])
                  (if (equal? sign "-") (- n) n))
                (string->number (string-append sign digits "e" (number->string scale))
                                10 'number-or-false 'decimal-as-inexact))))
        (opt (lit "-") "")
        (alt (lit "0") DIGITS)
        (opt (preceded (lit ".") DIGITS) "")
        (opt (pmap (lambda (e sign digits)
                     (if (equal? sign "-")
                         (- (digits->natural digits))
                         (digits->natural digits)))
                   (alt (lit "e") (lit "E"))
                   (opt (alt (lit "+") (lit "-")) "+")
                   DIGITS)
             0)))

; Natural
; The largest power of 10, up or down, by which NUMBER scales an exact
; number. Past it, NUMBER produces a float.
(define exact-scale 10000)

; String -> Natural
; The value of a string of decimal digits. To add one digit at a time is
; fastest for the short numbers that JSON usually holds. But it
; multiplies a larger number for each digit, so past 64 digits
; `string->number` is faster.
(define (digits->natural str)
  (if (<= (string-length str) 64)
      (for/fold ([n 0]) ([c (in-string str)])
        (+ (* n 10) (- (char->integer c) (char->integer #\0))))
      (string->number str)))

; Parser
; Matches a run of digits.
(define-parser DIGITS (span "0123456789"))

; Parser
; `span` matches plain text one run at a time, not one character at a
; time. So a long string does not cost one parser step per character.
(define-parser STRING
  (pmap (lambda (open pieces close) (apply string-append pieces))
        (lit "\"")
        (star (alt ESCAPE (span string-char?)))
        (lit "\"")))

; Parser
; Matches an escape sequence and produces the decoded character as a
; String. The parser matches the backslash one time. Then `alt` runs only
; the escape that the letter after it begins. It does not try each escape
; in turn.
(define-parser ESCAPE
  ; String String -> Parser
  ; Matches the letter of an escape and produces the decoded character.
  (let ([escaped (lambda (letter char) (pmap (const char) (lit letter)))])
    (preceded (lit "\\")
              (alt (escaped "\"" "\"")
                   (escaped "\\" "\\")
                   (escaped "/" "/")
                   (escaped "b" "\b")
                   (escaped "f" "\f")
                   (escaped "n" "\n")
                   (escaped "r" "\r")
                   (escaped "t" "\t")
                   UNICODE-ESCAPE))))

; Parser
; Matches the rest of a `\u` escape after its backslash, or the rest of a
; UTF-16 surrogate pair of them. Produces the character that it names as
; a String. A surrogate (one half of a UTF-16 pair) without its other
; half produces the replacement character U+FFFD. The `u` is a `lit`, so
; `alt` can see that a `\u` escape begins with it.
(define-parser UNICODE-ESCAPE
  (preceded (lit "u")
            (alt (pmap (lambda (high low)
                         (string (integer->char
                                  (+ first-supplementary
                                     (arithmetic-shift (- high first-high-surrogate)
                                                       surrogate-bits)
                                     (- low first-low-surrogate)))))
                       (where high-surrogate? CODE-UNIT)
                       (preceded (lit "\\u") (where low-surrogate? CODE-UNIT)))
                 (pmap (lambda (n)
                         (string (if (surrogate? n)
                                     replacement-character
                                     (integer->char n))))
                       CODE-UNIT))))

; Parser
; Matches the four hexadecimal digits of a `\u` escape and produces the
; UTF-16 code unit that they name as a Natural. It has its own Run, not
; an `rx`, so that a missing digit fails at that digit, not at the start
; of the escape. The Run also adds up the digits as it reads them.
(define CODE-UNIT
  (parser
   (lambda (in i)
     (define s (input-text in))
     (let ([end (+ i 4)])
       (let loop ([j i] [n 0])
         (cond [(= j end) (matched n j)]
               [(and (< j (string-length s)) (hex-digit (string-ref s j)))
                => (lambda (d) (loop (add1 j) (+ (* n 16) d)))]
               [else (fail in j)]))))))

; Char -> [Maybe Natural]
; The value of `c` as a hexadecimal digit, or #f if it is not one.
(define (hex-digit c)
  (cond [(char<=? #\0 c #\9) (- (char->integer c) (char->integer #\0))]
        [(char<=? #\a c #\f) (+ 10 (- (char->integer c) (char->integer #\a)))]
        [(char<=? #\A c #\F) (+ 10 (- (char->integer c) (char->integer #\A)))]
        [else #f]))

; Natural
; A `\u` escape names a UTF-16 code unit, which only goes up to U+FFFF.
; A character from first-supplementary on, like U+1F600, takes two: a
; high surrogate, then a low surrogate, as in `\uD83D\uDE00`. Its code
; point minus first-supplementary has 20 bits. Each surrogate holds
; surrogate-bits of them, and the high surrogate holds the top half.
(define first-high-surrogate #xD800)
(define last-high-surrogate #xDBFF)
(define first-low-surrogate #xDC00)
(define last-low-surrogate #xDFFF)
(define first-supplementary #x10000)
(define surrogate-bits 10)

; Char
; Stands in for a surrogate without its other half.
(define replacement-character #\uFFFD)

; Natural -> Boolean
(define (high-surrogate? n) (<= first-high-surrogate n last-high-surrogate))
(define (low-surrogate? n) (<= first-low-surrogate n last-low-surrogate))
(define (surrogate? n) (<= first-high-surrogate n last-low-surrogate))

; Char -> Boolean
; Whether the character can occur in a JSON string without an escape.
(define (string-char? c)
  (not (or (char=? c #\") (char=? c #\\) (char<? c #\space))))

; -----------------
; ----- Lexer -----
; -----------------

; Lexer
; NUMBER and STRING are parsers over characters. So the Token of a number
; holds the Number, and the Token of a string holds the decoded String.
; Unlike a parser, a lexer is made when it is defined. So it comes after
; its rules.
(define json-lexer
  (lexer #:skip " \t\n\r"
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

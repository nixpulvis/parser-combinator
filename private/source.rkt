#lang racket/base

(provide input?
         input-text
         ->source
         new-source
         make-source
         inner-source
         noting-source
         source?
         source-text
         source-scanner
         source-chars
         source-depth
         source-notes
         source-start
         source-match
         no-lexer
         end-kind
         peek
         ends-text?)

; ------------------
; ----- Inputs -----
; ------------------

; An Input is one of:
; - String, text to parse as characters
; - Source, made by a lexer, text to parse as characters or Tokens
; `parse`, `run`, and a parser that you apply take an Input. `->source`
; makes a String into a Source. That is the one place where the two are
; different. So the combinators and each Run see only Sources. The
; character parsers, such as `lit`, match the text of a Source, and
; `tok` matches its Tokens. For both kinds of parser, positions are
; positions in the text.

; A Kind is one of:
; - Symbol, the kind of a Token, which a rule of a lexer names
; - `end-kind`, the kind of the Token at the end of the text
; - #f, where no Token begins

; A Scanner is a [Source Natural -> (values Kind Natural Match)]
; that a lexer in lex.rkt makes. From a position of the text of the
; Source, it skips the text between Tokens and matches the next Token.
; It produces the Kind of the Token, the position where the Token
; begins, and the Match of its lexer rule. That Match has its value and
; the position where it ends. If there is no Token, the Match is 'error.

; A Source is a (source String Scanner (or/c Source #f) Natural (or/c Notes #f) ...)
; - `text` is the text
; - `scanner` is the Scanner that finds its Tokens, or `no-lexer`
; - `chars` is a Source of the same text with no lexer, or #f if the
;   Scanner is `no-lexer`. The rules of the Scanner, which are parsers
;   over characters, run over it
; - `depth` is the number of `with-lexer` parsers that the Source is
;   inside. It is 0 for the Source that a parse begins with. For a
;   Source that `with-lexer` made, it is one more than the depth of the
;   Source that it was made from
; - `notes` is where a Run that you write records its failures while a
;   failed parse is explained, as error.rkt tells. At other times, it
;   is #f
; These fields do not change. A parse reads a Source, and writes to it
; only the Token that it keeps.
;
; Tokens are scanned when a parser asks for them, not before. The last
; Token is kept. `alt` asks for the Kind of the next Token, and the
; alternative that it selects asks again for the same Token. So no
; list of Tokens is made, and each Token is usually scanned one time.
; If the same position is scanned again, it gives the same Token. So
; the kept Token changes the speed of a parse, but not what it matches.
; - `at` is the position where the kept Token was asked for, or #f
; - `kind` is its Kind
; - `start` is where it begins, after the text that the Scanner skipped
; - `match` is the Match of its lexer rule
;
; It is authentic and sealed. So a check that a value is a Source is
; one comparison. Each access to a Source does this check.
; NOTE: This makes the canada.json and citm_catalog.json benches 1.05x
; faster than a plain struct.
(struct source (text scanner chars depth notes
                [at #:mutable] [kind #:mutable] [start #:mutable] [match #:mutable])
  #:constructor-name raw-source
  #:authentic #:sealed)

; Symbol
; The Kind of the Token at the end of the text. It is uninterned. So
; no kind of a lexer rule is equal to it, for any rule name.
(define end-kind (string->uninterned-symbol "end"))

; Scanner
; The Scanner of a Source made from a string. This Source has no Tokens.
; So a tok over it raises an error.
(define (no-lexer in i)
  (error 'tok "input was not made by a lexer"))

; String Scanner Natural -> Source
(define (source-of s scanner depth)
  (raw-source s scanner
              (and (not (eq? scanner no-lexer))
                   (raw-source s no-lexer #f 0 #f #f #f #f #f))
              depth #f #f #f #f #f))

; String Scanner -> Source
; Returns a Source for a parse to begin with.
(define (make-source s scanner)
  (source-of s scanner 0))

; Source Scanner -> Source
; Returns a Source of the text of `in` with the `scanner` of a different
; lexer. A `with-lexer` parser runs its parser over it.
(define (inner-source in scanner)
  (source-of (source-text in) scanner (add1 (source-depth in))))

; Source Notes -> Source
; Returns `in` with `notes`, where a Run that you write records its
; failures.
(define (noting-source in notes)
  (raw-source (source-text in) (source-scanner in) (source-chars in) (source-depth in) notes
              (source-at in) (source-kind in) (source-start in) (source-match in)))

; Any -> Boolean
(define (input? v)
  (or (string? v) (source? v)))

; Input -> String
; Returns the text of `in`.
(define (input-text in)
  (cond [(string? in) in]
        [(source? in) (source-text in)]
        [else (raise-argument-error 'input-text "input?" in)]))

; Symbol Input -> Source
; Returns `x` as a Source, for `who`. A String becomes a Source with no
; lexer.
(define (->source who x)
  (cond [(string? x) (make-source x no-lexer)]
        [(source? x) x]
        [else (raise-argument-error who "input?" x)]))

; Symbol Input -> Source
; Returns a new Source of the text of `x`, with its lexer, for `who`.
; Each parse runs over its own Source. So the Token that it keeps is
; its own too.
(define (new-source who x)
  (cond [(string? x) (make-source x no-lexer)]
        [(source? x) (make-source (source-text x) (source-scanner x))]
        [else (raise-argument-error who "input?" x)]))

; (peek in i) : Kind
; Returns the Kind of the Token after position `i` of `in`, after the
; text that is skipped there. `in` keeps this Token. So `source-start`
; and `source-match` are the values of that Token.
; It is a macro. So the check for the kept Token is written where it
; is used, and only the scan of a new Token calls a function.
(define-syntax-rule (peek in i)
  (let ([in* in] [i* i])
    (if (eq? i* (source-at in*))
        (source-kind in*)
        (scan! in* i*))))

; Source Natural -> Kind
; Scans the Token after position `i`, and keeps it, for `peek`.
(define (scan! in i)
  (let-values ([(kind start m) ((source-scanner in) (source-chars in) i)])
    (set-source-at! in i)
    (set-source-kind! in kind)
    (set-source-start! in start)
    (set-source-match! in m)
    kind))

; Source Natural -> Boolean
; Returns true if a match that ends at position `i` of `in` ends its
; text. That is true if `i` is the end. If there is a lexer, it is true
; if the next Token is the end. Text that a lexer skips is part of the
; Token after it, and the end is a Token.
(define (ends-text? in i)
  (if (eq? (source-scanner in) no-lexer)
      (= i (string-length (source-text in)))
      (eq? (peek in i) end-kind)))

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
; It's what `parse`, `run`, and a parser applied to it take. A String
; is made a Source by `->source`, the one place the two differ, so the
; combinators and every Run see only Sources. The character parsers,
; like `lit`, match a Source's text, and `tok` its Tokens. Positions
; are positions in the text, whichever a parser matches.

; A Kind is one of:
; - Symbol, the kind of a Token, which a lexer's rule names
; - `end-kind`, the kind of the Token at the end of the text
; - #f, where no Token begins

; A Scanner is a [Source Natural -> (values Kind Natural Match)]
; made by a lexer, in lex.rkt, that skips what's between Tokens from a
; position of the Source's text, and matches the next one. It produces
; the Token's Kind, where it begins, and its lexer rule's Match, with
; its value and where it ends, or 'error where there's no Token.

; A Source is a (source String Scanner (or/c Source #f) Natural (or/c Notes #f) ...)
; - `text` is the text
; - `scanner` is the Scanner that finds its Tokens, or `no-lexer`
; - `chars` is a Source of the same text with no lexer, which the
;   Scanner's rules, parsers over characters, run over, or #f when the
;   Scanner is `no-lexer`
; - `depth` is how many `with-lexer` parsers the Source is inside of: 0
;   for the one a parse begins with, and one more than that of the Source
;   it was made from for one that `with-lexer` made
; - `notes` is where a Run written by hand notes its failures while a
;   failed parse is explained, as error.rkt says, and otherwise #f
; None of those change. A parse reads a Source, and writes nothing to
; it but the Token it keeps.
;
; Tokens are scanned when a parser asks for them, not ahead of time, and
; the last one is kept: `alt` asks for the next Token's Kind, and the
; alternative it picks asks again for the same Token. So no list of
; Tokens is made, and each is usually scanned once. Scanning the same
; position again finds the same Token, so keeping one changes how fast
; a parse is, and not what it matches.
; - `at` is the position the kept Token was asked for at, or #f
; - `kind` is its Kind
; - `start` is where it begins, after what the Scanner skipped
; - `match` is its lexer rule's Match
;
; It's authentic and sealed, so checking that a value is a Source,
; which every access to it does, is one comparison.
; NOTE: That gains 1.05x speed in the canada.json and citm_catalog.json
; benches, over a plain struct.
(struct source (text scanner chars depth notes
                [at #:mutable] [kind #:mutable] [start #:mutable] [match #:mutable])
  #:constructor-name raw-source
  #:authentic #:sealed)

; Symbol
; The Kind of the Token at the end of the text. It's uninterned, so no
; lexer rule's kind is it, whatever the rule is named.
(define end-kind (string->uninterned-symbol "end"))

; Scanner
; The Scanner of a Source made from a string, which has no Tokens, so
; a tok over it raises an error.
(define (no-lexer in i)
  (error 'tok "input was not made by a lexer"))

; String Scanner Natural -> Source
(define (source-of s scanner depth)
  (raw-source s scanner
              (and (not (eq? scanner no-lexer))
                   (raw-source s no-lexer #f 0 #f #f #f #f #f))
              depth #f #f #f #f #f))

; String Scanner -> Source
; A Source for a parse to begin with.
(define (make-source s scanner)
  (source-of s scanner 0))

; Source Scanner -> Source
; A Source of the text of `in` with another lexer's `scanner`, for a
; `with-lexer` parser to run its parser over.
(define (inner-source in scanner)
  (source-of (source-text in) scanner (add1 (source-depth in))))

; Source Notes -> Source
; `in`, with `notes` for a Run written by hand to note its failures in.
(define (noting-source in notes)
  (raw-source (source-text in) (source-scanner in) (source-chars in) (source-depth in) notes
              (source-at in) (source-kind in) (source-start in) (source-match in)))

; Any -> Boolean
(define (input? v)
  (or (string? v) (source? v)))

; Input -> String
; The text of `in`.
(define (input-text in)
  (cond [(string? in) in]
        [(source? in) (source-text in)]
        [else (raise-argument-error 'input-text "input?" in)]))

; Symbol Input -> Source
; `x` as a Source, for `who`: a String is one with no lexer.
(define (->source who x)
  (cond [(string? x) (make-source x no-lexer)]
        [(source? x) x]
        [else (raise-argument-error who "input?" x)]))

; Symbol Input -> Source
; A new Source of `x`'s text, with its lexer, for `who`. A parse runs
; over one of its own, so the Token it keeps is its own too.
(define (new-source who x)
  (cond [(string? x) (make-source x no-lexer)]
        [(source? x) (make-source (source-text x) (source-scanner x))]
        [else (raise-argument-error who "input?" x)]))

; (peek in i) : Kind
; The Kind of the Token after position `i` of `in`, after what's
; skipped there, which `in` keeps, so `source-start` and `source-match`
; are that Token's.
; It's a macro, so the check for the kept Token is written out where
; it's used, and only scanning a new Token calls a function.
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
; Whether a match that ends at position `i` of `in` ends its text: `i`
; is the end, or with a lexer, the next Token is. What a lexer skips
; belongs to the Token after it, and the end is one.
(define (ends-text? in i)
  (if (eq? (source-scanner in) no-lexer)
      (= i (string-length (source-text in)))
      (eq? (peek in i) end-kind)))

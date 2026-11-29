#lang racket/base
(require (only-in "parse.rkt" [skip skip-chars])
         "private/source.rkt"
         "private/parser.rkt"
         "private/error.rkt")

(provide lexer
         (rename-out [scanning-lexer? lexer?])
         tok
         tokens
         with-lexer
         (struct-out token))

; ---------------------------
; ----- Lexing to Tokens -----
; ---------------------------

; A lexer is the first of two stages. It splits a String into Tokens. It
; drops what the grammar never needs to see, like whitespace and
; comments. Then a grammar written with `tok` parses the Tokens. The
; rules of a lexer are parsers over characters. So you write a lexer
; with the same combinators as any other grammar.
;
; The two stages run together. The lexer scans a Token from the String
; when the grammar asks for it, so no list of Tokens is made.

; A Lexer is a (scanning-lexer Scanner), made by `lexer`. You apply it
; to a String like a function. It then makes a Source of the String with
; its Scanner, for `parse` and the `tok`s of the grammar. To a program,
; the Source is an Input.

; A Token is a (token Symbol Any Natural Natural)
; a piece of the source text that a lexer recognized: its kind, its
; value, and where it begins and ends in the source text. `alt` picks
; its alternatives by the kind of the next Token, as it picks them by the
; next character in a String. Parsing does not make Tokens. Only `tokens`
; makes them, to show what a lexer sees.
(struct token (kind value start end) #:transparent)

; (lexer [kind parser] ...) : Lexer
; (lexer #:skip skip [kind parser] ...) : Lexer
; Makes a Lexer whose Tokens come after the text that `skip` matches. If
; `skip` is a String, the Tokens come after any run of its characters,
; as the `skip` parser matches. Without `skip`, it skips nothing. Each
; Token is matched by the `parser` of the first rule that matches some
; text. The Token has the `kind` of that rule (a Symbol, written as for
; `tok`) and the Value of the parser as its value. The lexer passes over
; a rule that matches no text, because a Token of no text never ends. As
; in `alt`, the lexer tries the rules in order, and the first to match
; wins. So the rule for a keyword goes before the rule for identifiers.
; The lexer tries only the rules that can begin with the next character.
(define-syntax lexer
  (syntax-rules ()
    [(_ #:skip skip [kind p] ...)
     (make-lexer skip (list (cons kind p) ...))]
    [(_ [kind p] ...)
     (make-lexer #f (list (cons kind p) ...))]))

; (or/c String Parser #f) [Listof (cons Symbol Parser)] -> Lexer
; A String `skip` is the `skip` parser of its characters. A #f `skip`
; skips nothing.
(define (make-lexer skip rules)
  (unless (or (not skip) (string? skip) (parser? skip))
    (raise-argument-error 'lexer "(or/c string? parser?)" skip))
  (for ([r (in-list rules)])
    (unless (symbol? (car r))
      (raise-argument-error 'lexer "symbol?" (car r)))
    (unless (parser? (cdr r))
      (raise-argument-error 'lexer "parser?" (cdr r))))
  (scanning-lexer (make-scanner (if (string? skip) (skip-chars skip) skip) rules)))

(struct scanning-lexer (scanner)
  #:property prop:procedure
  (lambda (self s)
    (unless (string? s)
      (raise-argument-error 'lexer "string?" s))
    (make-source s (scanning-lexer-scanner self))))

; (or/c Parser #f) [Listof (cons Symbol Parser)] -> Scanner
; A Scanner, as source.rkt defines it. From position `i` of the text of
; the Source, it skips what `skip` matches. Then it matches the first of
; `rules` that matches. It produces the kind of that rule, where its
; Token begins, and its Match. At the end of the text, it produces
; `end-kind`. If nothing matches, it produces #f and 'error.
; Its Source is one with no lexer, because its rules are parsers over
; characters.
;
; Like `alt`, it tries only the rules whose Start says that they can
; begin with the next character. `skip` is one of these rules, and it is
; tried first. So if there is nothing to skip, it costs no more than that
; check. If `skip` matches some text, the Scanner picks the rules again
; after it. It knows which rule matched, so it does not need to wrap the
; Value of each rule with its kind. It passes over a match of no text,
; from `skip` or from a rule. A match of some text begins with one of the
; characters of the Start of its parser. So only those characters count,
; also for a parser that can match nothing.
(define (make-scanner skip rules)
  (let* (; A #f kind marks `skip`.
         [rules (append (if skip (list (cons #f skip)) '()) rules)]
         [sts (for/list ([r (in-list rules)]) (start-of (cdr r)))]
         ; [Maybe Char] -> [Listof (cons (or/c Symbol #f) Parser)]
         [for-char
          (lambda (c)
            (for/list ([r (in-list rules)] [st (in-list sts)]
                       #:when (or (not st) (and c (memv c (start-chars st)))))
              r))]
         ; [Maybe Char] -> [Listof (cons (or/c Symbol #f) Run)]
         [runs-for-char
          (lambda (c)
            (for/list ([r (in-list (for-char c))])
              (cons (car r) (parser-run (cdr r)))))]
         [otherwise (runs-for-char #f)]
         [ascii (for/vector #:length 128 ([n (in-range 128)])
                  (runs-for-char (integer->char n)))]
         [others (for*/hasheqv ([st (in-list sts)] #:when st
                                [c (in-list (start-chars st))]
                                #:when (>= (char->integer c) 128))
                   (values c (runs-for-char c)))]
         ; Char -> [Listof (cons (or/c Symbol #f) Run)]
         [runs-for (lambda (c)
                     (if (< (char->integer c) 128)
                         (vector-ref ascii (char->integer c))
                         (hash-ref others c (lambda () otherwise))))])
    (case-lambda
      [(in i)
       (let ([s (source-text in)])
         (let next ([i i])
           (if (= i (string-length s))
               (values end-kind i 'error)
               (let loop ([rs (runs-for (string-ref s i))])
                 (if (null? rs)
                     (values #f i 'error)
                     (let ([m ((cdar rs) in i)])
                       (cond [(or (symbol? m) (= (matched-end m) i))
                              (loop (cdr rs))]
                             [(caar rs) (values (caar rs) i m)]
                             [else (next (matched-end m))])))))))]
      ; Source Natural #t -> (values (or/c Symbol #f) Natural)
      ; If no Token begins at `i`, traces each rule that can begin
      ; there. Produces the kind of the rule that got furthest, and where
      ; it got to. If no rule got past `i`, produces #f and `i`. It is
      ; only for an error message.
      [(in i explain)
       (for/fold ([kind #f] [at i])
                 ([r (in-list (for-char (string-ref (source-text in) i)))] #:when (car r))
         (let-values ([(m f) (trace (cdr r) in i)])
           (if (and f (> (failure-at f) at))
               (values (car r) (failure-at f))
               (values kind at))))])))

; Symbol -> Parser
; Symbol Any -> Parser
; Matches one Token of the kind `kind` and produces its value. If you
; also give a `value`, it matches only a Token whose value is `equal?` to
; it, such as a keyword among the identifiers. Then the error says that
; it expects that value. It needs the Source of a lexer. If it gets a
; Source without a lexer, it raises an error.
(define tok
  (case-lambda
    [(kind)
     (unless (symbol? kind)
       (raise-argument-error 'tok "symbol?" kind))
     (parser
      (lambda (in i)
        (if (eq? (peek in i) kind)
            (source-match in)
            'error))
      (start (list kind) #f)
      kind
      #:expects (list kind))]
    [(kind value)
     (unless (symbol? kind)
       (raise-argument-error 'tok "symbol?" 0 kind value))
     (parser
      (lambda (in i)
        (if (and (eq? (peek in i) kind)
                 (equal? (matched-value (source-match in)) value))
            (matched value (matched-end (source-match in)))
            'error))
      (start (list kind) #f)
      kind
      #:expects (list (format "~a ~s" kind value)))]))

; Lexer Parser -> Parser
; Matches what `p` matches, over the Tokens that `lex` finds from where
; it runs. With it, a grammar over characters can use a grammar over
; Tokens for part of its text, such as a JSON value after a key in a
; config file. Also, a grammar over Tokens can use the Tokens of another
; lexer for part of its text, such as the code inside a string. The
; positions are the same in both. So `p` starts where the grammar around
; it is, and that grammar continues where the match of `p` ends. What
; `lex` skips belongs to the Token after it. So `p` takes the skipped
; text before its Tokens, and none after.
;
; If the Source is one of `lex`, `p` runs over it as it is. If not, `p`
; runs over a Source of `lex`, and that Source marks its match with
; `lexed`. So `parse` can see that what `lex` skips after the match ends
; the text. The error gives the furthest point of the parse inside it in
; the Tokens of that Source. Nothing is known about the first characters
; of `p`, so `alt` always tries it.
(define (with-lexer lex p)
  (unless (scanning-lexer? lex)
    (raise-argument-error 'with-lexer "lexer?" lex))
  (unless (parser? p)
    (raise-argument-error 'with-lexer "parser?" p))
  (let ([scanner (scanning-lexer-scanner lex)])
    (parser
     (lambda (in i)
       (if (eq? (source-scanner in) scanner)
           (run p in i)
           (let* ([inner (inner-source in scanner)]
                  [m (run p inner i)])
             (if (symbol? m)
                 'error
                 (lexed-by inner m)))))
     #:trace (lambda (in i)
               (trace p
                      (if (eq? (source-scanner in) scanner)
                          in
                          (inner-source in scanner))
                      i)))))

; Lexer String -> [Listof Token]
; The Tokens that `lex` finds in `s`, to see what a grammar over them
; sees. It raises an error where no rule matches, as `parse` does there.
(define (tokens lex s)
  (unless (scanning-lexer? lex)
    (raise-argument-error 'tokens "lexer?" 0 lex s))
  (unless (string? s)
    (raise-argument-error 'tokens "string?" 1 lex s))
  (let ([in (lex s)])
    (let loop ([i 0] [acc '()])
      (let ([kind (peek in i)])
        (cond [(eq? kind end-kind) (reverse acc)]
              [(not kind) (raise-failure 'tokens (failure i in '() #f))]
              [else
               (let ([m (source-match in)])
                 (loop (matched-end m)
                       (cons (token kind (matched-value m) (source-start in) (matched-end m))
                             acc)))])))))

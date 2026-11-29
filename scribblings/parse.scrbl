#lang scribble/manual

@(require "shared.rkt"
          (for-label racket/base
                     racket/contract/base
                     parser-combinator/parse
                     (submod parser-combinator/parse positions)
                     (only-in parser-combinator/lex tok with-lexer)
                     (only-in parser-combinator/json json-lexer)))

@(define Value @tech{Value})
@(define Parser @tech{Parser})
@(define Result @tech{Result})
@(define Input @tech{Input})
@(define Lexer @tech{Lexer})

@title[#:tag "parse"]{Parsers and Combinators}

@defmodule[parser-combinator/parse #:packages ("parser-combinator")
           #:use-sources ((submod parser-combinator/parse positions))]

@defform[(define-parser id parser-expr)]{
 defines @racket[id] as a @Parser that behaves like @racket[parser-expr].

 Unlike @racket[define], @racket[define-parser] does not evaluate
 @racket[parser-expr] until the first run of @racket[id]. So a parser can
 refer to itself, and to parsers that are defined later in the module. After
 that first run, @racket[id] keeps the parser that it built. So
 @racket[parser-expr] is evaluated only one time.

 The parser also has the name @racket[id]. It prints with that name. If a parse
 fails inside it, the errors from @racket[parse] give that name.

@examples[#:eval parse-eval
(code:comment "Parser")
(code:comment "matches balanced parentheses, such as \"(()())\",")
(code:comment "and produces a list for each pair")
(define-parser PARENS
  (star (unwrap (lit "(") PARENS (lit ")"))))

(parse PARENS "(()())")
(eval:error (parse PARENS "(()"))
PARENS
]}

@defproc[(parse [p #,Parser] [in #,Input]) #,Value]{
 runs @racket[p] on @racket[in] and returns the @Value that @racket[p]
 produces. If you apply @racket[p] directly, it can match only the start of
 @racket[in]. But @racket[parse] requires @racket[p] to match all of
 @racket[in]. If @racket[p] fails or leaves text at the end, @racket[parse]
 raises @racket[exn:fail]. There is one exception: text that a lexer skips, for
 example trailing whitespace. This text can stay at the end if the last match
 was a @racket[with-lexer] parser.

 The error gives the line and column where the parse got furthest. That is the
 furthest position where a parser failed, or where the match of @racket[p]
 ended. The error can also add these fields, one per line:

@itemlist[
 @item{@tt{lexing:} if the lexer cannot read a token there, this field gives the
 kind of token whose rule got furthest. A kind is the symbol that names a
 token's type. The error points to where that rule stopped. The error leaves out
 the other fields, because the grammar has no part in reading a token.}
 @item{@tt{expected:} what can match there. This is the text of a @racket[lit],
 a character of a @racket[span] given a string, the kind of a @racket[tok], the
 end of input, or the name of a named parser that can start there. But
 @racket[rx], @racket[where], and parsers made from a predicate or a @Run do
 not tell what they expect.}
 @item{@tt{in:} the innermost named parser that started before that point and
 was still running there. @racket[define-parser] gives a parser its name. So
 does @racket[parser], if you give it a name.}
]

 To fill in these fields, @racket[parse] runs @racket[p] a second time. So
 if a parse fails, the functions that you gave to @racket[pmap] and
 @racket[where] run more than one time. This is also true for each @Run that
 you wrote by hand.

@examples[#:eval parse-eval
(parse (lit "hi") "hi")
(eval:error (parse (lit "hi") "bye"))
(eval:error (parse (lit "hi") "high"))
(define-parser GREETING
  (seq (lit "hi ") (alt (lit "you") (lit "all"))))
(eval:error (parse GREETING "hi yall"))
]}

@; -----------------------------------------------------------------------------
@section[#:tag "data"]{Data Definitions}

@deftype{Value} : @racket[any/c]

A @Value is the data that a @Parser produces when it matches. The parsers in
this library produce plain Racket values:
@itemlist[
 @item{@racket[emp] produces the @Value that you give it, or @racket['()]}
 @item{@racket[lit], @racket[rx], and @racket[span] produce the matched text, a
 string}
 @item{@racket[skip] produces @racket['()]}
 @item{@racket[seq] produces the list of its parsers' @|Value|s}
 @item{@racket[alt] produces the @Value of the parser that matched}
 @item{@racket[opt] produces its parser's @Value, or its default if its parser
 fails}
 @item{@racket[star] and @racket[plus] produce the list of their parser's
 @|Value|s}
 @item{@racket[where] produces its parser's @|Value|, if its condition is true}
 @item{@racket[unwrap], @racket[preceded], and @racket[terminated] produce the
 @Value of the parser that they do not drop}
 @item{@racket[sep*] and @racket[sep+] produce the list of their parser's
 @|Value|s, without the separators'}
]

The data that your program wants, for example a number or a struct of your
own, comes from @racket[pmap]:
@itemlist[
 @item{@racket[pmap] produces whatever its function returns, given its parsers'
 @|Value|s}
]

@deftype[#:also (list #'input?)]{Input} : @racket[input?]

An @Input is what a parser reads. It is a string, or it is what a @Lexer
makes from a string. A lexer, for example @racket[json-lexer], splits text
into tokens, so its @Input is the same text split into tokens. Parsers over
characters, like @racket[lit], work on both kinds of @|Input|. But parsers
over tokens, like @racket[tok], need the @Input of a lexer, or a
@racket[with-lexer] around them to lex the string for them.

@defproc[#:link-target? #f (input? [v any/c]) boolean?]{
 returns @racket[#t] if @racket[v] is an @|Input|: a string, or what a @Lexer
 makes from one.}

@(define result-bindings
   (list #'result #'result? #'result-value #'result-remaining))
@deftype[#:also result-bindings]{Result} : @racket[(or/c 'error result?)]

A @Result is one of:
@itemlist[
 @item{@racket['error], meaning the parser did not match}
 @item{@racket[(result _value _remaining)], meaning the parser matched the start
 of its input. The parser produced @racket[_value] and did not consume
 @racket[_remaining]. If the input was a string, @racket[_remaining] is also a
 string. If not, it is a lexer's @Input for the rest of the text.}
]

@defstruct*[#:link-target? #f
            result ([value #,Value] [remaining #,Input]) #:transparent]{
 represents a match. A @Parser that you apply returns one of these when it
 matches. See @|Result|.}

@deftype{Parser} : @racket[parser?]

A @Parser is made by the combinators below, or by @racket[parser] from a
@tech{Run} (see @secref["run-parsers"]). If you give a combinator a different
value, it raises @racket[exn:fail:contract] immediately, while it builds the
grammar. A parser matches only the start of its input, that is, a
@emph{prefix}. It is the job of @racket[parse] to make sure that the parser
matches the whole input.

Parsers are also functions. So you can apply one directly to an @Input, such
as a string. It returns a @|Result|:

@examples[#:eval parse-eval
((lit "hi") "high")
((lit "hi") "bye")
]

Internally, parsers give positions to each other, and do not copy the input.
If you apply a parser, it copies the remaining text one time, for its @|Result|.

@; -----------------------------------------------------------------------------
@section[#:tag "primitive"]{Primitive Parsers}

@defproc[(emp [v any/c '()]) #,Parser]{
 returns a @Parser that always matches and consumes no input. The @Value is
 @racket[v]. @racket[emp] makes a parser. It is not a parser itself. So you
 write it as @racket[(emp)], with parentheses.

@examples[#:eval parse-eval
((emp) "abc")
((emp 0) "abc")
]}

@defproc[(lit [str string?]) #,Parser]{
 returns a @Parser that matches the text @racket[str] at the start of its
 input. The @Value is @racket[str].

@examples[#:eval parse-eval
((lit "-") "-1.35")
((lit "hi") "high")
((lit "high") "hi")
((lit "") "walrus")
]}

@defproc[(rx [pattern regexp?]) #,Parser]{
 returns a @Parser that matches @racket[pattern] at the start of its input. A
 match later in the input does not count. The @Value is the matched text.
 @racket[pattern] can be a @racket[regexp] or a @racket[pregexp], for example
 @racket[#rx"[^ab]"] or @racket[#px"\\d+"].

@examples[#:eval parse-eval
((rx #rx"[^ab]") "cab")
((rx #rx"[^ab]") "bad")
((rx #px"\\d+") "42x")
((rx #rx"a|b") "xb")
]}

@defproc[(span [ok? (or/c (-> char? any/c) string?)]) #,Parser]{
 returns a @Parser that matches the longest run of one or more characters at
 the start of its input that @racket[ok?] accepts. It fails if @racket[ok?]
 does not accept the first character, or if no input remains. The @Value is the
 matched text. @racket[ok?] can be a function, or a string of the characters to
 accept.

@examples[#:eval parse-eval
((span char-alphabetic?) "abc123")
((span char-numeric?) "abc")
((span "01") "0110 2")
]

 A @racket[span] matches the same text as an @racket[rx] for a character class,
 for example @racket[(rx #rx"[a-z]+")]. But if the runs are short, a
 @racket[span] costs less. Each regexp match has a cost, even for one character
 or none. A @racket[span] only checks characters. But it always takes the
 longest run, so it cannot match a fixed number of characters. For that, use an
 @racket[rx] like @racket[(rx #px"[0-9]{4}")].}

@defproc[(skip [ok? (or/c (-> char? any/c) string?)]) #,Parser]{
 returns a @Parser that matches the longest run of zero or more characters at
 the start of its input that @racket[ok?] accepts, where @racket[ok?] is the
 same as for @racket[span]. It always matches, and the @Value is
 @racket['()]. Use it for text that a grammar passes over, like whitespace.

@examples[#:eval parse-eval
((skip " \t") "  \tx")
((skip " \t") "x")
]

 It matches the same text as @racket[(pmap (lambda (_) '()) (opt (span ok?)))],
 but it does not copy the text that it skips.}

@; -----------------------------------------------------------------------------
@section[#:tag "combinator"]{Combinators}

@defproc[(pmap [f procedure?] [p #,Parser] ...+) #,Parser]{
 returns a @Parser that runs each @racket[p] in order. Each @racket[p] starts
 where the one before it stopped. If a @racket[p] fails, the whole parser
 fails. The @Value is the result of @racket[f], called with the @|Value|s of
 the @racket[p]s in order, one argument for each parser. @racket[map] calls its
 function in the same way, with one element from each list.

 If there is one @racket[p], @racket[f] converts its @|Value|. If there are
 more, @racket[f] combines them. @racket[f] can also ignore some of them, to
 drop delimiters. For the usual cases of this, see @racket[unwrap],
 @racket[preceded], and @racket[terminated].

@examples[#:eval parse-eval
((pmap string->number (rx #px"\\d+")) "42!")
((pmap length (star (lit "a"))) "aab")
((pmap string-append (lit "a") (lit "b")) "abc")
((pmap string-append (lit "a") (lit "b")) "acb")
(parse (pmap (lambda (l x r) (string->symbol x))
             (lit "(") (rx #rx"[a-z]+") (lit ")"))
       "(abc)")
]

 @racket[f] must accept as many arguments as there are @racket[p]s. If not,
 @racket[pmap] raises @racket[exn:fail:contract] when it makes the parser, that
 is, before it parses any input.

@examples[#:eval parse-eval
(eval:error
 (pmap (lambda (a b) a) (lit "a") (lit "b") (lit "c")))
]}

@defproc[(seq [p #,Parser] ...+) #,Parser]{
 returns a @Parser that runs each @racket[p] in order. The @Value is the list
 of the @racket[p]s' @|Value|s, in order. It is the same as
 @racket[(pmap list p ...)].

@examples[#:eval parse-eval
((seq (lit "a") (lit "b")) "abc")
((seq (lit "a") (lit "b")) "acb")
]}

@defproc[(alt [p #,Parser] ...) #,Parser]{
 returns a @Parser that tries each @racket[p] in order, on the same input. It
 behaves like the first one that matches. If none of them matches, it fails.
 So with no parsers, it always fails.

@examples[#:eval parse-eval
((alt (lit "a") (lit "b")) "bc")
((alt (lit "a") (lit "b")) "c")
((alt (lit "x") (lit "y") (lit "z")) "zebra")
]

 The choice is @emph{ordered} and final. After a @racket[p] matches,
 @racket[alt] does not go back to try the ones after it. This is true even if
 the rest of the grammar then fails. So if one alternative is a prefix of
 another, list the longer one first.

@examples[#:eval parse-eval
(eval:error
 (parse (seq (alt (lit "a") (lit "ab")) (lit "c"))
        "abc"))
(parse (seq (alt (lit "ab") (lit "a")) (lit "c"))
       "abc")
]

 To save time, @racket[alt] looks at the next character of its input. It does
 not try the alternatives that cannot start with that character. For example,
 each kind of value in JSON starts with different characters. If each
 alternative starts with its own characters, only one of them runs, for any
 number of alternatives. This does not change what @racket[alt] matches. It
 changes only how many alternatives it tries.

 But @racket[alt] can pass over an alternative only if it knows the characters
 that the alternative starts with. A @racket[lit] starts with the first
 character of its string. A @racket[span] or @racket[skip] given a string starts
 with any character in that string. Parsers built with the combinators start
 like the parsers inside them. So @racket[(seq (lit "-") _p)] starts with
 @racket[#\-], and @racket[(alt (lit "a") (lit "b"))] with @racket[#\a] or
 @racket[#\b].

 Any other parser can start with any character, so @racket[alt] always tries
 it. This includes @racket[rx], a @racket[span] or @racket[skip] given a
 function, and parsers made with @racket[parser]. It also includes each parser
 built with one of those at its start, for example
 @racket[(seq (rx #px"\\d") _p)].}

@defproc[(opt [p #,Parser] [default any/c '()]) #,Parser]{
 returns a @Parser that behaves like @racket[p] if @racket[p] matches. If not,
 it matches, consumes no input, and produces @racket[default]. It is the same
 as @racket[(alt p (emp default))].

@examples[#:eval parse-eval
((opt (lit "-")) "-5")
((opt (lit "-")) "5")
((opt (lit "-") "+") "5")
]}

@defproc[(star [p #,Parser]) #,Parser]{
 returns a @Parser that matches @racket[p] zero or more times, as many times as
 possible. The @Value is the list of the matches' @|Value|s, in order.

@examples[#:eval parse-eval
((star (lit "a")) "aab")
((star (lit "a")) "b")
]

 Like the choice of @racket[alt], the matches are final. @racket[star] takes as
 many as possible. It does not go back to take fewer, even if the rest of the
 grammar then fails. So @racket[(seq (star (lit "a")) (lit "a"))] never
 matches. The @racket[star] takes each @racket["a"] and leaves none for the
 @racket[lit].

 To prevent an infinite loop, @racket[star] stops when @racket[p] matches and
 consumes no input. It does not include that match. This is important for a
 @racket[p] that can match the empty string, for example @racket[(opt _q)].

@examples[#:eval parse-eval
((star (opt (lit "a"))) "aab")
]}

@defproc[(plus [p #,Parser]) #,Parser]{
 returns a @Parser that matches @racket[p] one or more times. The @Value is the
 list of the matches' @|Value|s, the same as for @racket[star].

@examples[#:eval parse-eval
(parse (plus (lit "a")) "aa")
(eval:error (parse (plus (lit "a")) ""))
]}

@defproc[(where [ok? (-> #,Value any/c)] [p #,Parser]) #,Parser]{
 returns a @Parser that matches what @racket[p] matches, but only if
 @racket[ok?] accepts its @|Value|. If not, it fails at the position where
 @racket[p] started. So the error from @racket[parse] points at the text that
 @racket[p] matched. The @Value is the @Value of @racket[p].

@examples[#:eval parse-eval
(define NUMBER (pmap string->number (rx #px"\\d+")))
(define BYTE (where byte? NUMBER))
(parse BYTE "200")
(eval:error (parse (seq (lit "x=") BYTE) "x=300"))
]}

@defproc[(unwrap [left #,Parser] [body #,Parser] [right #,Parser]) #,Parser]{
 returns a @Parser that runs @racket[left], @racket[body], and @racket[right]
 in order. Its @Value is the @Value of @racket[body]. It is the same as
 @racket[(pmap (lambda (l b r) b) left body right)]. Use it to drop the text
 around a value, for example brackets or whitespace.

@examples[#:eval parse-eval
(define SPACES (skip " "))
(parse (unwrap SPACES (lit "x") SPACES) "  x ")
]}

@defproc[(preceded [skipped #,Parser] [p #,Parser]) #,Parser]{
 returns a @Parser that runs @racket[skipped] and then @racket[p]. Its @Value is
 the @Value of @racket[p]. It is the same as
 @racket[(pmap (lambda (_ v) v) skipped p)]. Use it to drop punctuation in front
 of a value.

@examples[#:eval parse-eval
(parse (preceded (lit "$") (rx #px"\\d+")) "$42")
]}

@defproc[(terminated [p #,Parser] [skipped #,Parser]) #,Parser]{
 returns a @Parser that runs @racket[p] and then @racket[skipped]. Its @Value is
 the @Value of @racket[p]. It is the same as
 @racket[(pmap (lambda (v _) v) p skipped)].

@examples[#:eval parse-eval
(parse (terminated (rx #px"\\d+") (lit "%")) "42%")
]}

@defproc[(sep* [p #,Parser] [sep #,Parser]) #,Parser]{
 returns a @Parser that matches @racket[p] zero or more times, with a
 @racket[sep] between each match. The @Value is the list of @racket[p]'s
 @|Value|s, in order, without the separators. It is the same as
 @racket[(opt (sep+ p sep))]. So unlike @racket[sep+], it also matches the
 empty string, and produces @racket['()].

@examples[#:eval parse-eval
(define DIGITS (rx #px"\\d+"))
(parse (sep* DIGITS (lit ",")) "1,22,333")
(parse (sep* DIGITS (lit ",")) "")
(eval:error (parse (sep+ DIGITS (lit ",")) ""))
]

 A @racket[sep] matches only together with the @racket[p] after it. So
 @racket[sep*] does not consume a @racket[sep] at the end.

@examples[#:eval parse-eval
((sep* DIGITS (lit ",")) "1,22,")
]}

@defproc[(sep+ [p #,Parser] [sep #,Parser]) #,Parser]{
 returns a @Parser that matches @racket[p] one or more times, with a
 @racket[sep] between each match, the same as @racket[sep*]. It is the same as
 @racket[(pmap cons p (star (preceded sep p)))].

@examples[#:eval parse-eval
(parse (sep+ DIGITS (lit ",")) "1,22")
(parse (sep+ DIGITS (lit ",")) "1")
]}

@; -----------------------------------------------------------------------------
@section[#:tag "run-parsers"]{Writing Parsers by Hand}

@(define Match @tech{Match})
@(define Run @tech{Run})

@defmodule[(submod parser-combinator/parse positions) #:packages ("parser-combinator")]

Every @Parser is made either by the combinators above, or by @racket[parser]
from a @Run that you write by hand. Use the combinators when you can. They know
the characters that each parser can start with. So @racket[alt] can pass over
alternatives that cannot match. The combinators also tell @racket[parse] where
they failed, for its errors. Write a @Run for what the combinators cannot do.
Examples are a grammar that depends on what it matched before, such as a count
and then that many items, and a fast loop over characters.

@deftype{Run} : @racket[(-> input? exact-nonnegative-integer? (or/c 'error matched?))]

A @Run is given an @Input and a position in its text. It matches from that
position, and returns a @|Match|.

@deftype{Match} : @racket[(or/c 'error matched?)]

A @Match is one of:
@itemlist[
 @item{@racket['error], meaning the parser did not match}
 @item{@racket[(matched _value _end)], meaning the parser matched and
 produced @racket[_value]. The match ended immediately before position
 @racket[_end] of the input's text.}
]

@defstruct*[matched ([value #,Value] [end exact-nonnegative-integer?]) #:transparent]{
 represents a match. A @Run returns one of these when it matches. See
 @|Match|.}

A @Run works in any grammar, the same as the combinators, if it obeys these
rules:
@itemlist[
 @item{Read the text with @racket[input-text]. The @Input can be the @Input of a
 lexer, so it is not always a string.}
 @item{Return @racket[(matched _value _end)], where @racket[_end] is the
 position immediately after the match, or @racket['error].}
 @item{Run other parsers with @racket[run]. Give it your own @Input and a
 position. Then the other parsers work over tokens and over characters.}
 @item{If you read the text yourself and find an error, fail with
 @racket[(fail _in _j)] at the bad position @racket[_j]. Then the error from
 @racket[parse] points there. A plain @racket['error] fails at the start
 position of the @Run instead. But if a parser that you ran with @racket[run]
 fails, it already tells where. In that case, @racket['error] is sufficient.}
 @item{If your match ends with the match of a @racket[with-lexer] parser, return
 the @Match from @racket[run] without change. Do not build a new
 @racket[matched]. That @Match tells @racket[parse] that the text the lexer
 skips can end the input, for example trailing whitespace. A new
 @racket[matched] loses this data.}
]

@racket[alt] cannot know how a parser made with @racket[parser] starts. So
it always tries it. If each match of your @Run starts with the same text, match
that text with a @racket[lit] first, and write the @Run for the rest. Then
@racket[alt] can pass over it.

@defform*[((parser run-expr)
           (parser run-expr name-expr))
          #:contracts ([run-expr #,Run]
                       [name-expr (or/c symbol? #f)])]{
 makes a @Parser from a @|Run|. If you apply the parser to an @Input, it calls
 its @Run from position @racket[0] and changes the @Match into a @|Result|.

@examples[#:eval positions-eval
(code:comment "Char-Predicate -> Parser")
(code:comment "matches one character that `ok?` accepts")
(define (char-where ok?)
  (parser
   (lambda (in i)
     (define s (input-text in))
     (if (and (< i (string-length s))
              (ok? (string-ref s i)))
         (matched (string (string-ref s i)) (add1 i))
         'error))))
(parse (plus (char-where char-alphabetic?)) "abc")
((char-where char-numeric?) "7up")
]

 The value of @racket[name-expr] names the parser, the same as @racket[id] does
 for @racket[define-parser]. If there is no name, or the name is @racket[#f],
 the parser prints as
 @racketresultfont{#<procedure>}.

@examples[#:eval positions-eval
(parser (lambda (in i) 'error) 'NEVER)
(parser (lambda (in i) 'error))
]

 @racket[parser] is a form, not a function. So you cannot give it to
 @racket[apply] or use it as a value. A form builds the parser at the location
 of its @Run in the code. The Racket compiler optimizes this better than a
 function call, so parsing is faster.}

@defproc[(parser? [v any/c]) boolean?]{
 returns @racket[#t] if @racket[v] is a @|Parser|: one made by @racket[parser],
 or by one of the combinators.}

@defproc[(input-text [in #,Input]) string?]{
 returns the text of @racket[in], which a @Run reads from the position that
 it gets. This is the text itself, not a copy.}

@defproc[(run [p #,Parser] [in #,Input] [i exact-nonnegative-integer?])
         #,Match]{
 runs @racket[p] on @racket[in] from position @racket[i], and returns a
 @|Match|. A @Run uses it to run other parsers on its own input. If
 @racket[p] is not a @Parser, or @racket[i] is past the end of the text of
 @racket[in], it raises @racket[exn:fail:contract].

@examples[#:eval positions-eval
(code:comment "Parser -> Parser")
(code:comment "matches a digit n, then n of `p`, and produces their list")
(define (counted p)
  (parser
   (lambda (in i)
     (let ([n (run (rx #rx"[0-9]") in i)])
       (if (symbol? n)
           'error
           (let loop ([k (string->number (matched-value n))]
                      [i (matched-end n)]
                      [vs '()])
             (if (zero? k)
                 (matched (reverse vs) i)
                 (let ([m (run p in i)])
                   (if (symbol? m)
                       'error
                       (loop (sub1 k)
                             (matched-end m)
                             (cons (matched-value m) vs)))))))))))
(run (counted (lit "ab")) "x2ababab" 1)
(parse (counted (lit "ab")) "3ababab")
(eval:error (parse (counted (lit "ab")) "2ababab"))
]}

@defproc[(fail [in #,Input] [i exact-nonnegative-integer?]) 'error]{
 returns @racket['error], for a @Run to fail with. It also tells
 @racket[parse] that the parse got to position @racket[i] of @racket[in]. If no
 other parser gets further, the error from @racket[parse] points there. So a
 @Run can point at the bad character, not at its start position. If
 @racket[i] is past the end of the text of @racket[in], @racket[fail] raises
 @racket[exn:fail:contract].

 A @Run needs @racket[fail] only for errors that it finds in the text itself,
 as @racket[TWO-DIGITS] does below. A parser that it ran with @racket[run]
 already tells where it failed. So after such a parser fails,
 @racket['error] is sufficient, as in @racket[counted] above.

@examples[#:eval positions-eval
(code:comment "Parser")
(code:comment "matches two digits")
(define TWO-DIGITS
  (parser
   (lambda (in i)
     (define s (input-text in))
     (let loop ([j i])
       (cond [(= j (+ i 2))
              (matched (substring s i j) j)]
             [(and (< j (string-length s))
                   (char-numeric? (string-ref s j)))
              (loop (add1 j))]
             [else (fail in j)])))))
(parse TWO-DIGITS "42")
(eval:error (parse TWO-DIGITS "4x"))
]}

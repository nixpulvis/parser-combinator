#lang scribble/manual

@(require "shared.rkt"
          (for-label racket/base
                     racket/contract/base
                     parser-combinator/parse
                     parser-combinator/lex
                     (only-in parser-combinator/json json-lexer)))

@(define Parser @tech{Parser})
@(define Input @tech{Input})
@(define Lexer @tech{Lexer})

@title[#:tag "lex"]{Lexers}

@defmodule[parser-combinator/lex #:packages ("parser-combinator")]

A @emph{lexer} is the first stage of parsing. It splits text into
@emph{tokens}. A token is one unit of text, for example a number, a name, or a
punctuation mark. The lexer also drops text that the grammar does not use, such
as whitespace and comments. Then a grammar that uses @racket[tok] parses the
tokens. The grammar never mentions the text that the lexer dropped. The rules of
a lexer are also @|Parser|s over characters. So you write them with the same
combinators as any other grammar.

But the two stages run together. The lexer reads a token only when the grammar
asks for it, so no list of tokens is made. A lexer turns a string into an
@|Input|. @racket[parse] takes an @Input the same as it takes a string.

@deftype{Lexer} : @racket[lexer?]

@racket[lexer] makes a @|Lexer|. A @Lexer is a function. If you apply it to a
string, you get an @Input for a grammar over the tokens of the string. By
convention, the name of a lexer is the name of the language that it splits, for
example @racket[json-lexer]. The names of parsers are in capitals, such as
@racket[SUM] below.

@defproc[(lexer? [v any/c]) boolean?]{
 returns @racket[#t] if @racket[v] is a @Lexer, made by @racket[lexer].}

@defform*[((lexer [kind rule] ...)
           (lexer #:skip skip [kind rule] ...))
          #:contracts ([skip (or/c string? #,Parser)]
                       [kind symbol?]
                       [rule #,Parser])]{
 returns a @|Lexer|. Before each token, the lexer skips the text that
 @racket[skip] matches. A string is short for @racket[(skip _string)], that
 is, any run of the characters in the string. Otherwise @racket[skip] is a
 @|Parser|. So the skipped text, for example comments, can have its own
 grammar. If you do not give @racket[skip], the lexer skips no text.

 The first @racket[rule] that matches some text makes each token. The kind of
 the token is the @racket[kind] of that rule. A kind is the symbol that names
 the type of a token. You write it as a quoted symbol, the same as for
 @racket[tok]. The value of the token is the @tech{Value} of the rule. A token
 cannot be empty, so the lexer passes over a rule that matches no text.

@examples[#:eval lex-eval
(define sum-lexer
  (lexer #:skip " "
         ['num (pmap string->number (rx #px"\\d+"))]
         ['plus (lit "+")]))
(define SUM (sep+ (tok 'num) (tok 'plus)))
(parse SUM (sum-lexer "1 + 2 +3"))
(eval:error (parse SUM (sum-lexer "1 + + 2")))
]

 The lexer tries the rules in order, the same as @racket[alt]. The first match
 wins, even when a later rule can match more text. For example, a rule for the
 keyword @tt{if} can come before the rule for names. Then the name @tt{iffy}
 becomes the token @tt{if} and then the token @tt{fy}. To prevent this, let the
 rule for names also match keywords. Then find each keyword in the grammar with
 the @racket[value] argument of @racket[tok].

 A lexer finds the possible first characters of each rule when you make it, not
 when it first runs. So you must define a lexer after its rules and after all
 parsers that they use. This includes parsers that you make with
 @racket[define-parser], because Racket evaluates them at that time.}

@defproc*[([(tok [kind symbol?]) #,Parser]
           [(tok [kind symbol?] [value any/c]) #,Parser])]{
 returns a @Parser that matches one token of kind @racket[kind] and produces
 its value. If you give @racket[value], the @Parser matches only a token whose
 value is @racket[equal?] to @racket[value], for example one keyword among the
 names. Then the error from @racket[parse] says that it expected that kind with
 that value. @racket[tok] needs an @Input that a lexer made. If you give it a
 plain string, it raises @racket[exn:fail].

 @racket[alt] selects its alternatives by the kind of the next token, in the
 same way that it selects them by the next character of a string. So if each
 alternative starts with a different kind of token, only one alternative runs.

@examples[#:eval lex-eval
(parse (seq (tok 'num 1) (tok 'plus) (tok 'num))
       (sum-lexer "1+2"))
(eval:error (parse (tok 'num) "1"))
]

 Parsers over characters, such as @racket[lit], also work in a grammar over
 tokens. But they match the text at the exact position of the grammar. So
 unlike @racket[tok], they do not skip text first.

@examples[#:eval lex-eval
(parse (seq (tok 'num) (lit "!")) (sum-lexer "5!"))
((seq (tok 'num) (lit "!")) (sum-lexer "5 !"))
]}

@defproc[(with-lexer [lex #,Lexer] [p #,Parser]) #,Parser]{
 returns a @Parser that runs @racket[p] over the tokens that @racket[lex]
 finds. It starts at the position where it runs. So you can put a grammar over
 tokens inside a grammar over characters. You can also put it inside a grammar
 that uses a different lexer. If the @Input is one that @racket[lex] made,
 @racket[p] runs on its tokens.

 @racket[lex] skips text, for example whitespace, only before a token. So
 @racket[p] consumes the whitespace before each of its tokens. It does not
 consume the whitespace after its last token. The grammar around @racket[p] gets
 that whitespace. The end of the input is the one exception. There,
 @racket[parse] lets text that @racket[lex] skips stay after the match of
 @racket[p].

 If a parse fails inside @racket[p], the error from @racket[parse] names the
 token of @racket[lex] that it found there.

@examples[#:eval lex-eval
(define SUM-SETTING
  (seq (lit "sum=")
       (with-lexer sum-lexer SUM)
       (lit ";")))
(parse SUM-SETTING "sum=1 + 2;")
(eval:error (parse SUM-SETTING "sum=1 + + 2;"))
]}

@defproc[(tokens [lex #,Lexer] [str string?]) (listof token?)]{
 returns the tokens that @racket[lex] finds in @racket[str]. Use it to see the
 tokens that a grammar over them gets. If no rule matches, it raises
 @racket[exn:fail] with the same type of message as @racket[parse]. The message
 tells what it found and where. It also tells the kind of the token that it was
 in the middle of, if there is one.

@examples[#:eval lex-eval
(tokens sum-lexer "1 + 2")
(eval:error (tokens sum-lexer "1 + 2x"))
]}

@defstruct*[token ([kind symbol?]
                   [value any/c]
                   [start exact-nonnegative-integer?]
                   [end exact-nonnegative-integer?])
            #:transparent]{
 represents a token, that is, its kind, its value, and its start and end
 positions in the text. Parsing does not make token structures. Only
 @racket[tokens] makes them.}

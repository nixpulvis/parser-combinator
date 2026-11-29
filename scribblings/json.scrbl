#lang scribble/manual

@(require "shared.rkt"
          (for-label racket/base
                     racket/contract/base
                     parser-combinator/parse
                     parser-combinator/json
                     (submod parser-combinator/json tokens)
                     (only-in parser-combinator/lex with-lexer lexer? tok)))

@(define Value @tech{Value})
@(define JSON @tech{JSON})
@(define Parser @tech{Parser})
@(define Lexer @tech{Lexer})
@(define json-site @link["https://www.json.org"]{JSON web site})

@title[#:tag "json"]{JSON}

@defmodule[parser-combinator/json #:packages ("parser-combinator")]

This library parses JSON text into Racket values. See the @|json-site| for more
about JSON. The library uses only @racketmodname[parser-combinator/parse] and
@racketmodname[parser-combinator/lex]. So its source is also a larger example
of how to use them.

@; -----------------------------------------------------------------------------
@section[#:tag "json-values"]{JSON Values}

@deftype{JSON} : @racket[any/c]

A @JSON is one of:
@itemlist[
 @item{@racket['null], for @tt{null}}
 @item{a @racket[boolean?], for @tt{true} and @tt{false}}
 @item{a @racket[number?], for a JSON number. It is exact. But a number with a
 very large exponent is a float (see @racket[NUMBER])}
 @item{a @racket[string?], for a JSON string}
 @item{a @racket[(listof #,JSON)], for a JSON array}
 @item{an immutable @racket[(and/c hash-eq? (hash/c symbol? #,JSON))], for a
 JSON object, mapping each name to its value}
]

An empty array is @racket['()] and an empty object is @racket[#hasheq()]. So
you can always tell the types of value apart with @racket[list?],
@racket[hash?], and the other predicates above. If a name occurs more than once
in an object, the last value wins. The order of the names is not kept.

@examples[#:eval json-eval
(code:comment "{\"a\": [1, 2], \"b\": {}}")
(define obj (string->json "{\"a\": [1, 2], \"b\": {}}"))
(hash-ref obj 'a)
(list-ref (hash-ref obj 'a) 1)
]

@defproc[(string->json [str string?]) #,JSON]{
 parses @racket[str] as a JSON value. It ignores whitespace around the value.
 If @racket[str] is not valid JSON, it raises @racket[exn:fail]. The message
 tells where it stopped and what it found there. It is the same as
 @racket[(parse VALUE (json-lexer str))].

@examples[#:eval json-eval
(string->json "[]")
(string->json "-1.5e3")
(code:comment "[1, {\"foo\": false}, null]")
(string->json "[1, {\"foo\": false}, null]")
(eval:error (string->json "[1, 2"))
]

 It decodes escape sequences in strings. For example, @tt{\n} becomes a
 newline character. See @racket[STRING] for more.

@examples[#:eval json-eval
(code:comment "\"a\\nb\"")
(string->json "\"a\\nb\"")
]}

@; -----------------------------------------------------------------------------
@section[#:tag "json-grammar"]{Grammar}

This library parses JSON in two stages. First, @racket[json-lexer] splits the
text into tokens and drops the whitespace between them. A token is one unit of
text, for example a number, a string, or a comma. Then a grammar parses the
tokens.

The parsers @racket[VALUE], @racket[ARRAY], @racket[OBJECT], and @racket[PAIR]
are that grammar with the lexer in it. So you can use them directly on a
string. You can also use them as part of a larger grammar of your own.

Be careful with whitespace. The lexer skips whitespace before a token, but never
after a token. So a value consumes the whitespace before it. It does not
consume the whitespace after it. The grammar around the value must match that
whitespace. The end of the input is the one exception. There, @racket[parse]
lets whitespace stay after a value.

@examples[#:eval json-eval
(code:comment "whitespace around the full text is permitted")
(parse VALUE "  null ")
(code:comment "whitespace before a value is also permitted")
(parse (seq (lit "x=") VALUE (lit ";")) "x= [1, 2];")
(code:comment "but nothing here matches the space after a value")
(eval:error (parse (seq (lit "x=") VALUE (lit ";")) "x= [1, 2] ;"))
]

But @racket[NUMBER] and @racket[STRING] are different. They are the rules of
the lexer for those two tokens. So they parse characters and do not skip
whitespace.

@defthing[json-lexer #,Lexer]{
 is the @Lexer for JSON. If you apply it to a string, it makes an @tech{Input}
 of JSON tokens. The grammar in @secref["json-tokens"] needs this @tech{Input}.
 Before each token, it skips the whitespace that JSON permits, that is,
 @racket[#\space], @racket[#\tab], @racket[#\newline], and @racket[#\return].

 The names of the tokens are the names in RFC 8259: @racket['begin-array]
 and @racket['end-array] for @tt["["] and @tt["]"], @racket['begin-object] and
 @racket['end-object] for @tt["{"] and @tt["}"], @racket['value-separator] for
 @tt[","], @racket['name-separator] for @tt[":"], and @racket['null],
 @racket['true], @racket['false], @racket['number], and @racket['string] for
 the values.

@examples[#:eval json-eval
(parse VALUE (json-lexer "  null "))
]}

@defthing[VALUE #,Parser]{
 matches any JSON value. It produces @racket[(quote null)], @racket[#t], or
 @racket[#f] for @tt{null}, @tt{true}, and @tt{false}, or what @racket[NUMBER],
 @racket[STRING], @racket[ARRAY], or @racket[OBJECT] produces.

@examples[#:eval json-eval
(parse VALUE "[1, true]")
(eval:error (parse VALUE "[1 2]"))
]}

@defthing[NUMBER #,Parser]{
 matches a JSON number. A JSON number has these parts, in this order:
 @itemlist[
  @item{an optional @tt{-}}
  @item{@tt{0}, or a non-zero digit and then any number of digits}
  @item{an optional fraction, that is, a @tt{.} and then one or more digits}
  @item{an optional exponent, that is, an @tt{e} or @tt{E}, an optional @tt{+}
  or @tt{-}, and then one or more digits}
 ]

 It produces an exact number, so there is no floating-point rounding. For
 example, @tt{0.1} is @racket[1/10]. But very large exponents are a problem. To
 make an exact number such as @tt{1e1000000000} takes time and memory in
 proportion to its exponent. So a few characters of JSON can use more memory
 than your computer has. To prevent this, @racket[NUMBER] produces the nearest
 float when a number is past a limit.

 The limit is on the scale, that is, the power of 10 that multiplies the
 digits. The scale is the exponent minus the number of fraction digits. If the
 scale is from -10000 to 10000, the number is exact. Otherwise it is the
 nearest float. RFC 8259 permits parsers to set limits such as this.

@examples[#:eval json-eval
(parse NUMBER "7")
(parse NUMBER "-1.5e2")
(parse NUMBER "1e10001")
(parse NUMBER "-2e-99999")
(eval:error (parse NUMBER "1."))
]}

@defthing[STRING #,Parser]{
 matches a JSON string, with its quotes. Between the quotes, it matches any
 character other than @tt{\}, @tt{"}, and the control characters U+0000 through
 U+001F. It also matches these escape sequences: @tt{\"}, @tt{\\}, @tt{\/},
 @tt{\b}, @tt{\f}, @tt{\n}, @tt{\r}, @tt{\t}, and @tt{\u} with four
 hexadecimal digits after it. The digits can be upper case or lower case.

 It produces the text between the quotes. It decodes each escape sequence into
 the character that it stands for. A @tt{\u} escape can only go up to U+FFFF.
 So JSON writes a character above U+FFFF as two @tt{\u} escapes in sequence.
 Most emoji are such characters. The two escapes are a @emph{surrogate pair}.
 @racket[STRING] decodes a pair into its one character. If half of a pair
 occurs alone, it decodes to the replacement character U+FFFD.

@examples[#:eval json-eval
(code:comment "\"hi\"")
(parse STRING "\"hi\"")
(code:comment "\"a\\tb \\u00e9 \\uD83D\\uDE00\"")
(parse STRING "\"a\\tb \\u00e9 \\uD83D\\uDE00\"")
(code:comment "\"\\uD83D!\"")
(parse STRING "\"\\uD83D!\"")
(code:comment "\"a b\" with a raw tab, which JSON does not permit")
(eval:error (parse STRING "\"a\tb\""))
]}

@defthing[ARRAY #,Parser]{
 matches a JSON array, that is, zero or more @racket[VALUE]s between brackets,
 with commas between them. It produces the list of values, in order.

@examples[#:eval json-eval
(parse ARRAY "[true, false]")
]}

@defthing[OBJECT #,Parser]{
 matches a JSON object, that is, zero or more @racket[PAIR]s between braces,
 with commas between them. It produces an immutable @racket[hasheq] from the
 name of each @racket[PAIR] to its value.

@examples[#:eval json-eval
(parse OBJECT "{}")
(code:comment "{\"a\": 1, \"b\": 2}")
(parse OBJECT "{\"a\": 1, \"b\": 2}")
]}

@defthing[PAIR #,Parser]{
 matches one name and value in a JSON object, for example @tt{"name": true}.
 It produces a pair of the name, as a symbol, and the value that @racket[VALUE]
 produces.

@examples[#:eval json-eval
(code:comment "\"a\": true")
(parse PAIR "\"a\": true")
]}

@; -----------------------------------------------------------------------------
@section[#:tag "json-tokens"]{Grammar over Tokens}

@defmodule[(submod parser-combinator/json tokens) #:packages ("parser-combinator")]

This is the JSON grammar alone, without the lexer in it. These parsers match
tokens with @racket[tok], not characters. So they never see whitespace. They
need an @tech{Input} that @racket[json-lexer] makes. Another lexer also works
if it makes the same kinds of token, for example one that also skips comments.
A kind is the symbol that names the type of a token.

The parsers in @secref["json-grammar"] are these parsers with the lexer added.
For example, @racket[VALUE] is @racket[(with-lexer json-lexer JSON-VALUE)].

@defthing[JSON-VALUE #,Parser]{
 matches what @racket[VALUE] does, over tokens.}

@defthing[JSON-ARRAY #,Parser]{
 matches what @racket[ARRAY] does, over tokens.}

@defthing[JSON-OBJECT #,Parser]{
 matches what @racket[OBJECT] does, over tokens.}

@defthing[JSON-PAIR #,Parser]{
 matches what @racket[PAIR] does, over tokens.}

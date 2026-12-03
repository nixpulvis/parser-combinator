#lang racket/base

; Helpers shared by the parser-combinator documentation.

(require scribble/example
         (only-in scribble/core toc-target2-element target-element)
         (only-in scribble/manual deftech racketidfont)
         (only-in scribble/manual-def id-to-target-maker)
         (only-in racket/sandbox call-in-sandbox-context))

(provide (all-from-out scribble/example)
         deftype
         parse-eval
         positions-eval
         quick-eval
         json-eval
         lex-eval)

; String [#:also (listof Identifier)] -> Content
; defines the term `name`, as deftech does. It also lists the term in the
; contents of the page under its section, in the font of a function
; definition. The bindings `ids` also link to it. This is for a
; definition made with #:link-target? #f, which leaves that definition
; out of the contents of the page, so that only the term is listed.
(define (deftype name #:also [ids '()])
  (cons (toc-target2-element #f (list (deftech name)) (list 'type name)
                             (racketidfont name))
        (for/list ([id (in-list ids)])
          ((id-to-target-maker id #t)
           '()
           (lambda (tag) (target-element #f '() tag))))))

; Example lines, with the "> " prompt, fit in this many columns, so that
; they fit on a phone screen. Example sources are wrapped to match.
(define example-columns 58)

; Module-Path ... -> Evaluator
; makes a sandboxed evaluator with racket/base and the given modules. The
; evaluator wraps printed results at example-columns
(define (make-doc-eval . mods)
  (define ev (make-base-eval))
  (call-in-sandbox-context
   ev
   (lambda ()
     ((dynamic-require 'racket/pretty 'pretty-print-columns) example-columns)))
  (ev `(require ,@mods))
  ev)

(define parse-eval (make-doc-eval 'parser-combinator/parse))
(define positions-eval
  (make-doc-eval 'parser-combinator/parse
                 '(submod parser-combinator/parse positions)))
(define quick-eval (make-doc-eval))
(define json-eval
  (make-doc-eval 'parser-combinator/parse 'parser-combinator/lex 'parser-combinator/json))
(define lex-eval (make-doc-eval 'parser-combinator/parse 'parser-combinator/lex))

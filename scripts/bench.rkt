#!/usr/bin/env racket
#lang racket/base
; Benchmarks string->json at git refs against each other. It can also
; benchmark Racket's own JSON parser, string->jsexpr. It uses the
; benchmark package, which is not a dependency of this package:
;
;   raco pkg install --auto --skip-installed benchmark
;
;   scripts/bench.rkt [--racket] [--merge] [--vs PARSER]
;                     [--group GROUP]... [--trials N] [--sizes N,...]
;                     [--plot FILE [--log-scale]] [ref ...]
;
; Run it inside a checkout. Git finds the repository from the current
; directory. The refs, the working tree and the fixtures come from that
; repository.
;
; Each ref is a git commit, such as a branch. The script benchmarks its
; json.rkt from a temporary worktree, for example to look for
; regressions in a branch against master. With no refs, the script
; benchmarks the working tree. It labels the working tree with the tag
; at HEAD, or else its branch, or else its abbreviated commit hash.
;
; With --merge, the script also benchmarks a merge of each combination
; of the refs. This shows how branches perform together before you merge
; them. The script skips combinations that conflict. It also skips
; combinations that merge to the same code as one that it benchmarked
; before. With --racket, it also benchmarks string->jsexpr, as the
; parser "racket".
;
; If there is more than one parser, the script also shows times relative
; to the times of the --vs parser. This parser is a ref, a merge such as
; my-branch+other-branch, or racket. If racket is benchmarked, it is the
; default. If not, the first ref is the default. --plot also writes a
; plot of the mean ms. With --vs, the plot shows the times relative to
; the --vs parser. --log-scale puts the plot on a log scale, so that a
; much slower parser does not flatten the rest.
;
; Each --group picks a group of inputs. "generated" is JSON of some
; shapes, made at each of the --sizes. "fixtures" is the JSON files in
; tests/fixtures. With no --group, the script uses the inputs of all
; groups.
;
;   scripts/bench.rkt --group fixtures
;   scripts/bench.rkt --plot bench.png master my-branch
;   scripts/bench.rkt --merge my-branch other-branch
;   scripts/bench.rkt --racket --vs master master my-branch
(require benchmark
         math/statistics
         plot
         racket/file
         racket/format
         racket/list
         racket/math
         racket/path
         racket/string)

; A Parser is a (cons String [String -> Any]): a label and a function
; that parses a JSON text.

(module+ main
  (require json
           racket/cmdline)
  (define racket? #f)
  (define merge? #f)
  (define vs #f)
  (define group-names '())
  (define trials 30)
  (define sizes #f)
  (define plot #f)
  (define log-scale? #f)
  ; String -> Path
  ; The path for the --plot file. If plot-file cannot get a format from
  ; the extension of the file, or if the directory of the file does not
  ; exist, raises a user error. So a bad --plot fails before any
  ; benchmark runs.
  (define (plot-path file)
    (let* ([path (path->complete-path file)]
           [ext (path-get-extension path)]
           [exts '(".png" ".jpg" ".jpeg" ".bmp" ".xbm" ".xpm" ".pdf" ".ps" ".svg")])
      (unless (and ext (member (string-downcase (bytes->string/utf-8 ext)) exts))
        (raise-user-error 'bench "--plot can't write ~a; use one of ~a"
                          file
                          (string-join exts ", ")))
      (let-values ([(dir name must-be-dir?) (split-path path)])
        (unless (directory-exists? dir)
          (raise-user-error 'bench "--plot can't write ~a; ~a doesn't exist" file dir)))
      path))
  (define refs
    (command-line
     #:once-each
     [("--racket") "Also benchmark Racket's own JSON parser, string->jsexpr, as the parser racket"
                   (set! racket? #t)]
     [("--merge") "Also benchmark a merge of each combination of the refs, skipping any that conflict"
                  (set! merge? #t)]
     [("--vs") parser "Show times relative to parser's, a ref, a merge such as a+b, or racket (default racket if benchmarked, else the first ref), and plot them relative to it too"
               (set! vs parser)]
     [("--trials") n "Times to run each benchmark (default 30)"
                   (set! trials (positive-integer "--trials" n))]
     [("--sizes") ns "Comma-separated input sizes in characters for the generated group (default 4000,8000,16000)"
                  (set! sizes (for/list ([s (in-list (string-split ns ","))])
                                (positive-integer "--sizes" s)))]
     [("--plot") file "Also plot the times to file, such as a .png, .svg, or .pdf"
                 (set! plot (plot-path file))]
     [("--log-scale") "Plot the times on a log scale, so a much slower parser doesn't flatten the rest"
                      (set! log-scale? #t)]
     #:multi
     [("--group") group "Benchmark the inputs of group, generated or fixtures, which can be given more than once (default all groups)"
                  (unless (assoc group groups)
                    (raise-user-error 'bench "--group ~a isn't a group; use one of ~a"
                                      group
                                      (string-join (map car groups) ", ")))
                  (set! group-names (append group-names (list group)))]
     #:args refs
     refs))
  (when (null? group-names)
    (set! group-names (map car groups)))
  (when (and sizes (not (member "generated" group-names)))
    (raise-user-error 'bench "--sizes needs --group generated"))
  (when (and merge? (< (length refs) 2))
    (raise-user-error 'bench "--merge needs at least two refs to merge"))
  (when (and log-scale? (not plot))
    (raise-user-error 'bench "--log-scale needs --plot"))
  ; The script makes the inputs before any checkout, so a missing fixture
  ; fails early. Inputs with the same name have the same text, so the
  ; script keeps only one of them.
  (define inputs
    (remove-duplicates
     (append-map (lambda (g) ((cdr (assoc g groups)) (or sizes '(4000 8000 16000))))
                 group-names)
     #:key car))
  (call-with-checkouts
   refs merge?
   (lambda (checkouts)
     ; If there is a Racket parser, it is first, to be the default --vs.
     (let ([parsers (append (if racket? (list (cons "racket" string->jsexpr)) '())
                            (for/list ([c (in-list checkouts)])
                              (cons (car c)
                                    (dynamic-require (build-path (cdr c) "json.rkt")
                                                     'string->json))))])
       (when (and vs (not (assoc vs parsers)))
         (raise-user-error 'bench "--vs ~a isn't a benchmarked parser; use one of ~a"
                           vs
                           (string-join (map car parsers) ", ")))
       ; With one parser, there is nothing to compare it to.
       (let ([baseline (and (> (length parsers) 1) (or vs (car (first parsers))))])
         (bench parsers baseline (and baseline vs #t) trials inputs plot log-scale?))))))

; [Listof Parser] (U String #f) Boolean Natural [Listof Input] (U Path #f) Boolean -> Void
; Benchmarks each parser on each input and prints the results. If there
; is a `plot`, it also plots them. A `baseline` is the label of one of
; the parsers. With a `baseline`, it also shows times relative to that
; parser. If `plot-relative?`, it also plots them relative to that
; parser. With `log-scale?`, the y-axis of the plot is a log scale.
(define (bench parsers baseline plot-relative? trials inputs plot log-scale?)
  (let* ([texts (make-immutable-hash inputs)]
         [parse-with (lambda (name label)
                       ((cdr (assoc label parsers)) (hash-ref texts name)))]
         [results
          (run-benchmarks
           (map car inputs)
           (list (map car parsers))
           parse-with
           ; Not timed: runs one time before the trials of each
           ; benchmark. It makes sure that the parser accepts the input,
           ; and it warms up the parser.
           #:build (lambda (name label)
                     (eprintf "~a, ~a\n" name label)
                     (parse-with name label)
                     (collect-garbage))
           #:extract-time 'delta-time
           #:num-trials trials
           #:make-name values)])
    (print-table results baseline)
    (when plot
      (plot-results results (and plot-relative? baseline) plot log-scale?))))

; An Input is a (cons String String): the name of a JSON text and the
; text. The name is a description of the text and its length in
; characters.

; String String -> Input
(define (input description text)
  (cons (format "~a ~a" description (string-length text)) text))

; A Group is a (cons String [[Listof Natural] -> [Listof Input]]): a
; name and a function that makes the inputs of the group from the
; --sizes.
(define groups
  (list (cons "generated"
              (lambda (sizes)
                (for*/list ([c (in-list cases)] [n (in-list sizes)])
                  (input (car c) ((cdr c) n)))))
        (cons "fixtures"
              (lambda (sizes)
                (for/list ([file (in-list (directory-list fixtures))]
                           #:when (path-has-extension? file #".json"))
                  (input (path->string (path-replace-extension file #""))
                         (file->string (build-path fixtures file))))))))

; Real-world JSON files, shared with the tests.
(define fixtures (build-path root "tests" "fixtures"))

; A Case is a (cons String [Natural -> String]): a name and a function
; that makes a JSON text of about the given size.
(define cases
  (let ()
    ; Natural String String String String -> String
    ; Repeats `item`, separated by `sep`, between `open` and `close`,
    ; until the result is at least `n` characters long.
    (define (repeat-to n open item sep close)
      (let loop ([count 1]
                 [len (+ (string-length open) (string-length item) (string-length close))])
        (if (>= len n)
            (string-append open (string-join (make-list count item) sep) close)
            (loop (add1 count) (+ len (string-length sep) (string-length item))))))
    (list
     (cons "objects"
           (lambda (n)
             (repeat-to n "["
                        "{\"id\": 12, \"name\": \"item\", \"tags\": [1, 2.5, true, null]}"
                        ", " "]")))
     (cons "numbers"
           (lambda (n) (repeat-to n "[" "-12.5e3" "," "]")))
     (cons "text"
           (lambda (n) (string-append "\"" (make-string (max 0 (- n 2)) #\a) "\"")))
     (cons "escapes"
           (lambda (n) (repeat-to n "[" "\"caf\\u00e9\\n\\uD83D\\uDE00\"" "," "]")))
     (cons "nesting"
           (lambda (n)
             (let ([depth (quotient n 2)])
               (string-append (make-string depth #\[) (make-string depth #\]))))))))

; [Listof benchmark-result] (U String #f) -> Void
; Prints the mean and 95% confidence interval of each result. It
; computes them as the plots from render-benchmark-alts do. If it gets
; the label of a `baseline` parser, it also names the parser of each
; result. It also shows the mean of each other parser relative to the
; mean of the baseline on the same input.
(define (print-table results baseline)
  ; Nonnegative-Real -> String
  ; Formats a ratio such as 1.5x, with two significant figures below 1x.
  ; So a parser 40 times faster does not show as 0.0x.
  (define (format-ratio x)
    (string-append (~r x #:precision (list '= (if (< 0 x 1)
                                                  (- 1 (exact-floor (log x 10)))
                                                  1)))
                   "x"))
  (let* (; Each column is (list header alignment [benchmark-result -> String]).
         [columns
          (append
           (list (list "input" 'left benchmark-result-name))
           (if baseline
               (list (list "parser" 'left (lambda (r) (car (benchmark-result-opts r)))))
               '())
           (list (list "mean ms" 'right (lambda (r) (~r (mean-time r) #:precision '(= 2))))
                 (list "± ms" 'right
                       (lambda (r)
                         (let ([times (benchmark-result-trial-times r)])
                           (~r (* 1.96 (/ (stddev times) (sqrt (length times))))
                               #:precision '(= 2))))))
           (if baseline
               (let ([relative (relative-to results baseline)])
                 (list (list (format "vs ~a" baseline) 'right
                             (lambda (r)
                               (let ([x (and (not (equal? (benchmark-result-opts r) (list baseline)))
                                             (relative r))])
                                 (if x (format-ratio x) "-"))))))
               '()))]
         [rows (cons (map car columns)
                     (for/list ([r (in-list results)])
                       (for/list ([c (in-list columns)]) ((caddr c) r))))]
         [widths (apply map (lambda cells (apply max (map string-length cells))) rows)])
    (newline)
    (for ([cells (in-list rows)])
      (displayln
       (string-join
        (for/list ([cell (in-list cells)]
                   [width (in-list widths)]
                   [align (in-list (map cadr columns))])
          (~a cell #:min-width width #:align align))
        "  ")))))

; [Listof benchmark-result] (U String #f) Path Boolean -> Void
; Plots the mean of each result. If there is a `baseline` parser, the
; mean is relative to the mean of that parser on the same input. If
; `log-scale?`, the plot is on a log scale.
(define (plot-results results baseline plot log-scale?)
  ; A log scale keeps a parser many times slower than the others from
  ; flattening their bars. It cannot reach 0, where the bars start. So
  ; it goes from half the smallest bar to twice the largest.
  (let* ([bars (filter-map (if baseline (relative-to results baseline) mean-time)
                           results)]
         [y-min (and log-scale? (/ (apply min bars) 2))]
         [y-max (and log-scale? (* (apply max bars) 2))])
    (parameterize ([plot-x-ticks no-ticks]
                   ; Slanted, so that the names of the inputs do not overlap.
                   [plot-x-tick-label-angle 30]
                   [plot-x-tick-label-anchor 'top-right]
                   [plot-y-transform (if log-scale? log-transform (plot-y-transform))]
                   ; If there are more powers of 10 in range than #:number,
                   ; log-ticks labels only every second one. So it gets
                   ; enough for all of them.
                   [plot-y-ticks (if log-scale?
                                     (log-ticks #:number (add1 (exact-ceiling (log (/ y-max y-min) 10))))
                                     (plot-y-ticks))]
                   ; Outside the plot, so that it cannot cover any bars.
                   [plot-legend-anchor 'outside-right-top])
      ; render-benchmark-alts needs a parser to normalize to, also when
      ; it does not normalize. So without a baseline, it gets the parser
      ; of the first result.
      (plot-file (render-benchmark-alts (if baseline
                                            (list baseline)
                                            (benchmark-result-opts (first results)))
                                        results
                                        #:format-opts car
                                        #:normalize? (and baseline #t))
                 plot
                 #:title "string->json"
                 #:x-label #f
                 #:y-label (string-append
                            (if baseline
                                (format "time relative to ~a" baseline)
                                "mean ms")
                            (if log-scale? ", log scale" ""))
                 #:y-min y-min
                 #:y-max y-max
                 #:width 1200)))
  (printf "\nplot written to ~a\n" plot))

; [Listof benchmark-result] String -> [benchmark-result -> (U Real #f)]
; Maps each result to its mean relative to the mean of the result of the
; `baseline` parser on the same input. If that mean is 0, maps it to #f.
(define (relative-to results baseline)
  (let ([base-means (for/hash ([r (in-list results)]
                               #:when (equal? (benchmark-result-opts r) (list baseline)))
                      (values (benchmark-result-name r) (mean-time r)))])
    (lambda (r)
      (let ([base (hash-ref base-means (benchmark-result-name r))])
        (and (not (zero? base)) (/ (mean-time r) base))))))

; benchmark-result -> Real
(define (mean-time r)
  (mean (benchmark-result-trial-times r)))

; String String -> Natural
(define (positive-integer flag str)
  (let ([n (string->number str)])
    (unless (exact-positive-integer? n)
      (raise-user-error 'bench "~a must be a positive integer, given ~s" flag str))
    n))

; Checks out the refs to benchmark. A submodule keeps the git helpers out
; of the rest of the script. It must be declared before it is required.
(module git racket/base
  (require racket/file
           racket/list
           racket/string
           racket/system)
  (provide call-with-checkouts
           root)

  ; [Listof String] Boolean [[Listof (cons String Path)] -> Any] -> Any
  ; Calls `proc` with a label and a checkout directory for each ref. It
  ; uses temporary worktrees and removes them after. With `merge?`, it
  ; checks out each combination of the refs: each ref alone and each
  ; merge of two or more of them. With no refs, the one checkout is this
  ; working tree, labeled by head-name.
  (define (call-with-checkouts refs merge? proc)
    ; Path [Listof [Listof String]] -> [Listof (cons String Path)]
    ; Checks out each list of refs into a worktree in `tmp`. It merges the
    ; rest of the refs into the first, and labels the worktree with the
    ; refs joined by "+". It skips any list that does not merge cleanly,
    ; with a note on stderr. It also skips any list whose code is the same
    ; as an earlier one, because that only times the same code again.
    (define (make-checkouts tmp ref-lists)
      (for/fold ([checkouts '()]
                 [labels-by-tree (hash)]
                 #:result (reverse checkouts))
                ([refs (in-list ref-lists)]
                 [i (in-naturals)])
        (let ([label (string-join refs "+")]
              [dir (path->string (build-path tmp (number->string i)))])
          (git root "worktree" "add" "--quiet" "--detach" dir (first refs))
          (let* ([failure
                  (for/or ([ref (in-list (rest refs))])
                    ; The merge commits go away with the worktree, so they
                    ; do not need the identity of the user.
                    (let-values ([(ok? out) (git? dir "-c" "user.name=bench" "-c" "user.email=bench@localhost"
                                                  "merge" "--quiet" "--no-edit" ref)])
                      (and (not ok?)
                           (begin (git? dir "merge" "--abort")
                                  (format "merging ~a failed:\n~a" ref out)))))]
                 [tree (and (not failure) (string-trim (git dir "rev-parse" "HEAD^{tree}")))]
                 [same (and tree (hash-ref labels-by-tree tree #f))])
            (cond [(or failure same)
                   (eprintf "skipping ~a: ~a\n" label (or failure (format "same code as ~a" same)))
                   (git root "worktree" "remove" "--force" dir)
                   (values checkouts labels-by-tree)]
                  [else
                   (values (cons (cons label (string->path dir)) checkouts)
                           (hash-set labels-by-tree tree label))])))))
    (if (empty? refs)
        (proc (list (cons (head-name) root)))
        (let ([tmp (make-temporary-directory "bench~a")])
          (dynamic-wind
           void
           (lambda ()
             (proc (make-checkouts tmp (if merge?
                                           (for*/list ([k (in-range 1 (add1 (length refs)))]
                                                       [c (in-list (combinations refs k))])
                                             c)
                                           (map list refs)))))
           (lambda ()
             (for ([dir (in-list (directory-list tmp #:build? #t))])
               (git root "worktree" "remove" "--force" (path->string dir)))
             (delete-directory/files tmp))))))

  ; -> String
  ; Names the HEAD of this working tree: a tag that points at it, or else
  ; its branch, or else its abbreviated commit hash.
  (define (head-name)
    (let-values ([(tag? tag) (git? root "describe" "--tags" "--exact-match" "HEAD")]
                 [(branch? branch) (git? root "symbolic-ref" "--quiet" "--short" "HEAD")])
      (string-trim (cond [tag? tag]
                         [branch? branch]
                         [else (git root "rev-parse" "--short" "HEAD")]))))

  ; Path-String String ... -> String
  ; Runs git in `dir` and returns what it printed. If git fails, raises a
  ; user error.
  (define (git dir . args)
    (let-values ([(ok? out) (apply git? dir args)])
      (unless ok?
        (raise-user-error 'bench "git ~a failed:\n~a" (string-join args " ") out))
      out))

  ; Path-String String ... -> (values Boolean String)
  ; Runs git in `dir`. Returns whether git succeeded and all that it
  ; printed.
  (define (git? dir . args)
    (let* ([out (open-output-string)]
           [ok? (parameterize ([current-output-port out]
                               [current-error-port out])
                  (apply system* (find-executable-path "git") "-C" dir args))])
      (values ok? (get-output-string out))))

  ; Path
  ; The top of the working tree that the script runs in. Git finds it
  ; from the current directory. The location of this file does not give
  ; it. After compilation, Racket finds this file through the link of the
  ; package, and that link can point at another checkout.
  (define root
    (string->path (string-trim (git (current-directory) "rev-parse" "--show-toplevel")))))

(require 'git)

;;; mutastructura - Relational Schema Migrations Powered by Lisp

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The configuration file in the working directory.  Four flat formats are
;; accepted -- JSON, YAML, TOML and Scheme -- and all of them name the same four
;; keys.  Only the shape needed for a flat string-to-string configuration is
;; understood: nested mappings, lists, tables, anchors and arbitrary Scheme are
;; refused rather than guessed at.
;;
;; The Scheme reader is intentionally not Guile's `read' and never `eval':
;; a configuration file is data, not code, and a file that carries `#` reader
;; syntax, a procedure call or a dotted tail where a value belongs is an error.
;; Parsing is still a reader in the ordinary sense, so a configuration can be
;; read without executing anything.

;;; Code:

(define-module (mutastructura config)
  #:declarative? #t
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-14)
  #:use-module (json)
  #:export (config-error read-configuration))

(define config-keys '(migrations connection database resources))

(define (config-error message)
  "Raise MESSAGE as a configuration error the command line reports cleanly."
  (raise-exception (make-exception-with-message message)))

(define (config-syntax-error path kind reason)
  "Raise a parse error naming PATH and its FORMAT and the REASON."
  (config-error
   (format #f "cannot read configuration ~a as ~a: ~a" path kind reason)))

(define (trim text)
  "TEXT without leading and trailing whitespace."
  (string-trim-both text char-set:whitespace))

(define (split-lines text)
  "TEXT split into lines, each without a trailing newline or carriage return."
  (map (lambda (line)
         (string-trim-both line (char-set #\space #\tab #\return)))
       (string-split text #\newline)))

(define (skip-spaces text i)
  "The first index at or after I whose character is not a space or tab."
  (let ((n (string-length text)))
    (let loop ((i i))
      (if (and (< i n)
               (or (char=? (string-ref text i) #\space)
                   (char=? (string-ref text i) #\tab)))
          (loop (+ i 1))
          i))))

(define (hex-value c)
  "The numeric value of hex digit C, or #f."
  (let ((n (char->integer c)))
    (cond
     ((and (>= n 48) (<= n 57)) (- n 48))
     ((and (>= n 65) (<= n 70)) (- n 55))
     ((and (>= n 97) (<= n 102)) (- n 87))
     (else #f))))

(define (valid-codepoint? value)
  "Whether VALUE is a Unicode scalar value."
  (and (<= 0 value #x10FFFF)
       (not (and (>= value #xD800) (<= value #xDFFF)))))

(define (hex->char text start count path kind)
  "Read COUNT hex digits of TEXT at START into one character."
  (let ((end (+ start count)))
    (if (> end (string-length text))
        (config-syntax-error path kind "incomplete Unicode escape")
        (let loop ((i start) (value 0))
          (if (= i end)
              (if (valid-codepoint? value)
                  (integer->char value)
                  (config-syntax-error path kind "Unicode escape out of range"))
              (let ((digit (hex-value (string-ref text i))))
                (if (not digit)
                    (config-syntax-error path kind "invalid Unicode escape")
                    (loop (+ i 1) (+ (* value 16) digit)))))))))

(define (decode-escape text i path kind)
  "Decode the escape at backslash index I of TEXT.

Answers `(cons string next-index)'.  The escapes understood are the ones the
three text formats share, plus Scheme's `\\xHH;' form."
  (let* ((n (string-length text))
         (next (and (< (+ i 1) n) (string-ref text (+ i 1)))))
    (if (not next)
        (config-syntax-error path kind "unterminated escape")
        (case next
          ((#\") (cons "\"" (+ i 2)))
          ((#\\) (cons "\\" (+ i 2)))
          ((#\/) (cons "/" (+ i 2)))
          ((#\b) (cons "\b" (+ i 2)))
          ((#\f) (cons "\f" (+ i 2)))
          ((#\n) (cons "\n" (+ i 2)))
          ((#\r) (cons "\r" (+ i 2)))
          ((#\t) (cons "\t" (+ i 2)))
          ((#\a) (cons "\a" (+ i 2)))
          ((#\v) (cons "\v" (+ i 2)))
          ((#\u)
           (let ((c (hex->char text (+ i 2) 4 path kind)))
             (cons (string c) (+ i 6))))
          ((#\U)
           (let ((c (hex->char text (+ i 2) 8 path kind)))
             (cons (string c) (+ i 10))))
          ((#\x)
           (let loop ((j (+ i 2)))
             (cond
              ((>= j n)
               (config-syntax-error path kind "unterminated \\x escape"))
              ((char=? (string-ref text j) #\;)
               (if (= j (+ i 2))
                   (config-syntax-error path kind "empty \\x escape")
                   (let ((value
                          (let digits ((k (+ i 2)) (v 0))
                            (if (= k j)
                                v
                                (let ((digit
                                       (hex-value (string-ref text k))))
                                  (if (not digit)
                                      (config-syntax-error
                                       path kind "invalid \\x escape")
                                      (digits (+ k 1) (+ (* v 16) digit))))))))
                     (if (valid-codepoint? value)
                         (cons (string (integer->char value)) (+ j 1))
                         (config-syntax-error path kind
                                              "Unicode escape out of range")))))
              (else (loop (+ j 1))))))
          (else
           (config-syntax-error path kind
                                (format #f "unknown escape \\~a" next)))))))

(define (parse-double-quoted text start path kind)
  "Parse a double-quoted string at index START of TEXT.

Answers `(cons string next-index)'.  Escapes are decoded."
  (let ((n (string-length text)))
    (let loop ((i (+ start 1)) (chars '()))
      (if (>= i n)
          (config-syntax-error path kind "unterminated string")
          (let ((c (string-ref text i)))
            (cond
             ((char=? c #\")
              (cons (list->string (reverse chars)) (+ i 1)))
             ((char=? c #\\)
              (let ((decoded (decode-escape text i path kind)))
                (loop (cdr decoded)
                      (append (reverse (string->list (car decoded))) chars))))
             (else (loop (+ i 1) (cons c chars)))))))))

(define (parse-yaml-single-quoted text start path kind)
  "Parse a YAML single-quoted string at index START of TEXT."
  (let ((n (string-length text)))
    (let loop ((i (+ start 1)) (chars '()))
      (if (>= i n)
          (config-syntax-error path kind "unterminated string")
          (let ((c (string-ref text i)))
            (cond
             ((char=? c #\')
              (if (and (< (+ i 1) n)
                       (char=? (string-ref text (+ i 1)) #\'))
                  (loop (+ i 2) (cons #\' chars))
                  (cons (list->string (reverse chars)) (+ i 1))))
             (else (loop (+ i 1) (cons c chars)))))))))

(define (parse-toml-literal text start path kind)
  "Parse a TOML literal (single-quoted) string at index START of TEXT."
  (let ((n (string-length text)))
    (let loop ((i (+ start 1)) (chars '()))
      (if (>= i n)
          (config-syntax-error path kind "unterminated string")
          (let ((c (string-ref text i)))
            (if (char=? c #\')
                (cons (list->string (reverse chars)) (+ i 1))
                (loop (+ i 1) (cons c chars))))))))

(define (trailing-comment-only? text i path kind)
  "Whether the rest of TEXT from I is whitespace and an optional comment."
  (let* ((n (string-length text))
         (j (skip-spaces text i)))
    (cond
     ((>= j n) #t)
     ((char=? (string-ref text j) #\#) #t)
     (else (config-syntax-error path kind
                                "unexpected text after quoted value")))))

(define (yaml-non-string? value)
  "Whether unquoted YAML VALUE would parse as a non-string scalar."
  (let ((lower (string-downcase value)))
    (or (member lower '("null" "~" "true" "false" "yes" "no" "on" "off"))
        (and (string->number value) #t))))

(define (parse-yaml-value rest path kind line-no)
  "Parse the YAML scalar after the colon on line LINE-NO."
  (let ((start (skip-spaces rest 0))
        (n (string-length rest)))
    (cond
     ((>= start n) "")
     ((char=? (string-ref rest start) #\")
      (let* ((decoded (parse-double-quoted rest start path kind))
             (after (cdr decoded)))
        (trailing-comment-only? rest after path kind)
        (car decoded)))
     ((char=? (string-ref rest start) #\')
      (let* ((decoded (parse-yaml-single-quoted rest start path kind))
             (after (cdr decoded)))
        (trailing-comment-only? rest after path kind)
        (car decoded)))
     (else
      ;; A plain scalar ends at a `#' that follows whitespace.
      (let loop ((i start))
        (cond
         ((>= i n)
          (yaml-plain-value rest start i path kind line-no))
         ((and (char=? (string-ref rest i) #\#)
               (or (= i start)
                   (char-whitespace? (string-ref rest (- i 1)))))
          (yaml-plain-value rest start i path kind line-no))
         (else (loop (+ i 1)))))))))

(define (yaml-plain-value text start end path kind line-no)
  "The unquoted YAML scalar TEXT[START..END], or #f for a non-string scalar."
  (let ((value (trim (substring text start end))))
    (cond
     ((string=? value "")
      (config-syntax-error path kind
                           (format #f "line ~a has no value" line-no)))
     ((or (string-prefix? "[" value) (string-prefix? "{" value))
      (config-syntax-error path kind
                           (format #f "line ~a uses a flow collection; only strings are supported"
                                   line-no)))
     ((or (string-prefix? "|" value) (string-prefix? ">" value))
      (config-syntax-error path kind
                           (format #f "line ~a uses a block scalar; only single-line strings are supported"
                                   line-no)))
     ((or (string-prefix? "&" value)
          (string-prefix? "*" value)
          (string-prefix? "!" value))
      (config-syntax-error path kind
                           (format #f "line ~a uses an anchor, alias or tag; only plain strings are supported"
                                   line-no)))
     ((yaml-non-string? value) #f)
     (else value))))

(define (yaml-split-mapping line path kind line-no)
  "Split a YAML mapping LINE into `(cons key rest-after-colon)'."
  (let ((n (string-length line)))
    (cond
     ((= n 0)
      (config-syntax-error path kind "empty mapping line"))
     ((or (char=? (string-ref line 0) #\")
          (char=? (string-ref line 0) #\'))
      (let* ((decoded (if (char=? (string-ref line 0) #\")
                          (parse-double-quoted line 0 path kind)
                          (parse-yaml-single-quoted line 0 path kind)))
             (after (skip-spaces line (cdr decoded))))
        (if (or (>= after n) (not (char=? (string-ref line after) #\:)))
            (config-syntax-error path kind
                                 (format #f "line ~a expects `key: value`" line-no))
            (cons (car decoded) (substring line (+ after 1) n)))))
     (else
      (let loop ((i 0))
        (cond
         ((>= i n)
          (config-syntax-error path kind
                               (format #f "line ~a expects `key: value`" line-no)))
         ((and (char=? (string-ref line i) #\:)
               (or (= (+ i 1) n)
                   (char-whitespace? (string-ref line (+ i 1)))))
          (let ((key (trim (substring line 0 i))))
            (if (string=? key "")
                (config-syntax-error path kind
                                     (format #f "line ~a has an empty key" line-no))
                (cons key (substring line (+ i 1) n)))))
         (else (loop (+ i 1)))))))))

(define (parse-yaml path text)
  "Parse flat YAML configuration TEXT into an alist of string keys and values."
  (let loop ((lines (split-lines text))
             (line-no 1)
             (started? #f)
             (ended? #f)
             (entries '()))
    (if (null? lines)
        (reverse entries)
        (let* ((line (trim (car lines)))
               (first (and (> (string-length line) 0)
                           (string-ref line 0))))
          (cond
           ((string=? line "")
            (loop (cdr lines) (+ line-no 1) started? ended? entries))
           ((char=? first #\#)
            (loop (cdr lines) (+ line-no 1) started? ended? entries))
           ((string=? line "---")
            (if (or started? ended?)
                (config-syntax-error path "YAML" "multiple documents are not supported")
                (loop (cdr lines) (+ line-no 1) #t ended? entries)))
           ((string=? line "...")
            (if ended?
                (config-syntax-error path "YAML" "multiple document ends")
                (loop (cdr lines) (+ line-no 1) started? #t entries)))
           (ended?
            (config-syntax-error path "YAML" "content after document end"))
           ((or (string=? line "-")
                (string-prefix? "- " line))
            (config-syntax-error path "YAML" "lists are not supported"))
           ((or (char=? first #\[) (char=? first #\{))
            (config-syntax-error path "YAML"
                                 "flow collections are not supported"))
           ((or (char=? first #\|) (char=? first #\>))
            (config-syntax-error path "YAML"
                                 "block scalars are not supported"))
           (else
            (let* ((mapping (yaml-split-mapping line path "YAML" line-no))
                   (key (car mapping))
                   (value (parse-yaml-value (cdr mapping) path "YAML" line-no)))
              (loop (cdr lines) (+ line-no 1) started? ended?
                    (cons (cons key value) entries)))))))))

(define (toml-bare-key? key)
  "Whether KEY is a TOML bare-key form."
  (and (> (string-length key) 0)
       (every (lambda (c)
                (or (char-alphabetic? c)
                    (char-numeric? c)
                    (char=? c #\_)
                    (char=? c #\-)))
              (string->list key))))

(define (toml-split-line line path line-no)
  "Split a TOML `key = value' LINE into `(cons key raw-value)'."
  (let ((n (string-length line)))
    (cond
     ((= n 0)
      (config-syntax-error path "TOML" "empty line"))
     ((or (char=? (string-ref line 0) #\")
          (char=? (string-ref line 0) #\'))
      (let* ((decoded (if (char=? (string-ref line 0) #\")
                          (parse-double-quoted line 0 path "TOML")
                          (parse-toml-literal line 0 path "TOML")))
             (after (skip-spaces line (cdr decoded))))
        (if (or (>= after n) (not (char=? (string-ref line after) #\=)))
            (config-syntax-error path "TOML"
                                 (format #f "line ~a expects `key = \"value\"`" line-no))
            (cons (car decoded)
                  (substring line (+ after 1) n)))))
     (else
      (let loop ((i 0))
        (cond
         ((>= i n)
          (config-syntax-error path "TOML"
                               (format #f "line ~a expects `key = \"value\"`" line-no)))
         ((char=? (string-ref line i) #\=)
          (let ((key (trim (substring line 0 i))))
            (if (not (toml-bare-key? key))
                (config-syntax-error path "TOML"
                                     (format #f "invalid key on line ~a" line-no))
                (cons key (substring line (+ i 1) n)))))
         (else (loop (+ i 1)))))))))

(define (parse-toml-value rest path line-no)
  "Parse the TOML string value after `=', rejecting non-string values."
  (let ((start (skip-spaces rest 0)))
    (if (>= start (string-length rest))
        (config-syntax-error path "TOML"
                             (format #f "line ~a has no value" line-no))
        (let ((c (string-ref rest start)))
          (cond
           ((char=? c #\")
            (let* ((decoded (parse-double-quoted rest start path "TOML"))
                   (after (cdr decoded)))
              (trailing-comment-only? rest after path "TOML")
              (car decoded)))
           ((char=? c #\')
            (let* ((decoded (parse-toml-literal rest start path "TOML"))
                   (after (cdr decoded)))
              (trailing-comment-only? rest after path "TOML")
              (car decoded)))
           (else
            (config-syntax-error path "TOML"
                                 (format #f "line ~a value must be a quoted string" line-no))))))))

(define (parse-toml path text)
  "Parse a flat TOML configuration TEXT into an alist of strings."
  (let loop ((lines (split-lines text)) (line-no 1) (entries '()))
    (if (null? lines)
        (reverse entries)
        (let ((line (trim (car lines))))
          (cond
           ((or (string=? line "")
                (char=? (string-ref line 0) #\#))
            (loop (cdr lines) (+ line-no 1) entries))
           ((char=? (string-ref line 0) #\[)
            (config-syntax-error path "TOML"
                                 "tables and arrays are not supported; keys must be top-level"))
           (else
            (let* ((mapping (toml-split-line line path line-no))
                   (key (car mapping))
                   (value (parse-toml-value (cdr mapping) path line-no)))
              (loop (cdr lines) (+ line-no 1)
                    (cons (cons key value) entries)))))))))

;;; ---------------------------------------------------------------------------
;;; A safe Scheme data reader
;;; ---------------------------------------------------------------------------

(define (scheme-delimiter? c)
  "Whether C ends a Scheme symbol."
  (or (char-whitespace? c)
      (char=? c #\()
      (char=? c #\))
      (char=? c #\;)
      (char=? c #\")
      (char=? c #\')))

(define (scheme-skip text i)
  "Skip whitespace and `;' comments in TEXT from index I."
  (let ((n (string-length text)))
    (let loop ((i i))
      (if (>= i n)
          i
          (let ((c (string-ref text i)))
            (cond
             ((char-whitespace? c) (loop (+ i 1)))
             ((char=? c #\;)
              (let scan ((j i))
                (if (or (>= j n) (char=? (string-ref text j) #\newline))
                    (loop j)
                    (scan (+ j 1)))))
             (else i)))))))

(define (scheme-parse-symbol text i path kind)
  "Parse one Scheme symbol at index I of TEXT."
  (let ((n (string-length text)))
    (let loop ((j i))
      (if (or (>= j n) (scheme-delimiter? (string-ref text j)))
          (if (= j i)
              (config-syntax-error path kind "expected a symbol")
              (cons (list 'symbol (substring text i j)) j))
          (loop (+ j 1))))))

(define (scheme-parse-expr text i path kind)
  "Parse one limited Scheme expression of TEXT at index I.

Answers `(cons node next-index)'.  Nodes are tagged lists: `(string s)',
`(symbol s)', `(list elements)', `(pair key value)' and `(quote node)'.
Nothing is evaluated or passed to Guile's reader."
  (let* ((n (string-length text))
         (i (scheme-skip text i)))
    (if (>= i n)
        (config-syntax-error path kind "unexpected end of file")
        (let ((c (string-ref text i)))
          (cond
           ((char=? c #\()
            (scheme-parse-list text (+ i 1) path kind))
           ((char=? c #\")
            (let ((decoded (parse-double-quoted text i path kind)))
              (cons (list 'string (car decoded)) (cdr decoded))))
           ((char=? c #\')
            (let ((inner (scheme-parse-expr text (+ i 1) path kind)))
              (cons (list 'quote (car inner)) (cdr inner))))
           ((char=? c #\))
            (config-syntax-error path kind "unexpected `)`"))
           ((char=? c #\#)
            (config-syntax-error path kind
                                 "reader syntax starting with `#' is not supported"))
           ((or (char=? c #\`) (char=? c #\,))
            (config-syntax-error path kind
                                 "quasiquote and unquote are not supported"))
           (else (scheme-parse-symbol text i path kind)))))))

(define (scheme-parse-list text i path kind)
  "Parse a Scheme list whose opening `(' is just before index I.

A dotted pair is accepted only for `(key . \"value\")' entries."
  (let ((n (string-length text)))
    (let loop ((i i) (items '()))
      (let ((i (scheme-skip text i)))
        (if (>= i n)
            (config-syntax-error path kind "unterminated list")
            (let ((c (string-ref text i)))
              (cond
               ((char=? c #\))
                (cons (list 'list (reverse items)) (+ i 1)))
               ((and (char=? c #\.)
                     (or (= (+ i 1) n)
                         (scheme-delimiter?
                          (string-ref text (+ i 1)))))
                (if (not (= (length items) 1))
                    (config-syntax-error path kind
                                         "a dotted pair needs exactly one key before the dot")
                    (let* ((tail (scheme-parse-expr text (+ i 1) path kind))
                           (after (scheme-skip text (cdr tail))))
                      (if (or (>= after n)
                              (not (char=? (string-ref text after) #\))))
                          (config-syntax-error path kind
                                               "a dotted pair needs exactly one value after the dot")
                          (cons (list 'pair (car items) (car tail))
                                (+ after 1))))))
               (else
                (let ((item (scheme-parse-expr text i path kind)))
                  (loop (cdr item) (cons (car item) items)))))))))))

(define (scheme-quote-node? node)
  "Whether NODE is `(quote X)' written as a list."
  (and (eq? (car node) 'list)
       (let ((elements (cadr node)))
         (and (= (length elements) 2)
              (eq? (car (car elements)) 'symbol)
              (string=? (cadr (car elements)) "quote")))))

(define (unwrap-scheme-quote node path kind)
  "Remove one or more `'' or `(quote ...)' wrappers around NODE."
  (cond
   ((eq? (car node) 'quote)
    (unwrap-scheme-quote (cadr node) path kind))
   ((scheme-quote-node? node)
    (unwrap-scheme-quote (cadr (cadr node)) path kind))
   (else node)))

(define (scheme-entry->pair node path kind)
  "Turn one Scheme alist entry NODE into a string-keyed pair.

A value that is not a string is a configuration error naming the format and
the key; procedure calls and other forms are never evaluated."
  (let* ((elements
          (cond
           ((and (eq? (car node) 'pair)
                 (pair? (cadr node))
                 (pair? (caddr node)))
            (list (cadr node) (caddr node)))
           ((and (eq? (car node) 'list) (= (length (cadr node)) 2))
            (cadr node))
           (else
            (config-syntax-error path kind
                                 "each entry must be `(key \"value\")' or `(key . \"value\")'"))))
         (key-node (car elements))
         (value-node (cadr elements)))
    (unless (eq? (car key-node) 'symbol)
      (config-syntax-error path kind "each key must be a symbol"))
    (unless (eq? (car value-node) 'string)
      (config-syntax-error
       path kind
       (format #f "value for key \"~a\" must be a string" (cadr key-node))))
    (cons (cadr key-node) (cadr value-node))))

(define (scheme-config->alist node path kind)
  "Convert the parsed NODE into an alist of string keys and values."
  (let ((node (unwrap-scheme-quote node path kind)))
    (unless (eq? (car node) 'list)
      (config-syntax-error path kind
                           "the configuration must be an association list"))
    (map (lambda (entry)
           (scheme-entry->pair entry path kind))
         (cadr node))))

(define (parse-scheme path text)
  "Parse a quoted association list in Scheme syntax without evaluating it."
  (let* ((parsed (scheme-parse-expr text 0 path "Scheme"))
         (after (scheme-skip text (cdr parsed))))
    (if (< after (string-length text))
        (config-syntax-error path "Scheme"
                             "unexpected text after the configuration")
        (scheme-config->alist (car parsed) path "Scheme"))))

(define (parse-json path text)
  "Parse JSON configuration TEXT, reporting invalid JSON as a config error."
  (catch #t
    (lambda ()
      (json->scm (open-input-string text)))
    (lambda args
      (config-syntax-error path "JSON" "invalid JSON"))))

;;; ---------------------------------------------------------------------------
;;; Discovery and shared validation
;;; ---------------------------------------------------------------------------

(define (config-file-entries)
  "The supported configuration file names, their format label and parser."
  (list (list ".mutastructura.json" "JSON" parse-json)
        (list ".mutastructura.yaml" "YAML" parse-yaml)
        (list ".mutastructura.yml" "YAML" parse-yaml)
        (list ".mutastructura.toml" "TOML" parse-toml)
        (list ".mutastructura.scm" "Scheme" parse-scheme)))

(define (validate-config path kind data)
  "Validate parsed DATA and answer the settings as symbols to strings."
  (unless (and (list? data)
               (every (lambda (entry)
                        (and (pair? entry) (string? (car entry))))
                      data))
    (config-error
     (format #f "configuration ~a must be a ~a object of key/value pairs"
             path kind)))
  (let loop ((keys (map car data)) (seen '()))
    (unless (null? keys)
      (if (member (car keys) seen)
          (config-error
           (format #f "duplicate key \"~a\" in ~a" (car keys) path))
          (loop (cdr keys) (cons (car keys) seen)))))
  (map (lambda (entry)
         (let* ((raw-key (car entry))
                (key (string->symbol raw-key)))
           (unless (memq key config-keys)
             (config-error
              (format #f "unknown key \"~a\" in ~a; known keys: ~a"
                      raw-key path
                      (string-join (map symbol->string config-keys) ", "))))
           (let ((value (cdr entry)))
             (unless (and (string? value) (not (string=? value "")))
               (config-error
                (format #f
                        "configuration key \"~a\" in ~a wants a non-empty string"
                        raw-key path)))
             (cons key value))))
       data))

(define (read-configuration)
  "The settings from the one configuration file in the working directory.

Supported files are `.mutastructura.json', `.mutastructura.yaml' or `.yml',
`.mutastructura.toml' and `.mutastructura.scm'.  A missing file gives `()'; more
than one file is an error, and so is a malformed file, a duplicate or unknown
key, or a value that is not a non-empty string."
  (let ((found (filter (lambda (entry)
                         (file-exists? (car entry)))
                       (config-file-entries))))
    (cond
     ((null? found) '())
     ((pair? (cdr found))
      (config-error
       (format #f
               "more than one configuration file is present (~a); keep only one"
               (string-join (map car found) ", "))))
     (else
      (let* ((entry (car found))
             (path (car entry))
             (format-label (cadr entry))
             (parser (caddr entry))
             (text (catch #t
                     (lambda () (call-with-input-file path get-string-all))
                     (lambda args
                       (config-error
                        (format #f "cannot open configuration ~a" path))))))
        (validate-config path format-label (parser path text)))))))

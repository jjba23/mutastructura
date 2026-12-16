;;; MUTASTRUCTURA - Relational Schema Migrations Powered by Lisp

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The command line, run in process against a real SQLite file: the output a
;; person reads is the interface, and the bootstrap ledger row that older
;; versions wrote is the case that made a plain `migrate' say `NOTHING TO DO!'
;; while a newer migration waited on disk.
;;
;; Every case makes its own directory under /tmp and removes it afterwards, so
;; the suite leaves nothing behind and one case cannot see another's files.

(define-module (veritas unit cli)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (veritas reporter)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 ftw)
  #:use-module (json)
  #:use-module (mutastructura mutastructura)
  #:use-module (mutastructura main)
  #:use-module (mutastructura persistence migration-runner)
  #:use-module (mutastructura persistence util)
  #:export (spec))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(define (scratch-directory tag)
  "A fresh directory under /tmp for one case."
  (let ((path (format #f "/tmp/mutastructura-cli-~a-~a-~a" tag
                      (car (gettimeofday)) (cdr (gettimeofday)))))
    (when (file-exists? path)
      (cleanup-directory! path))
    (mkdir path)
    path))

(define (cleanup-directory! path)
  (when (file-exists? path)
    (system* "rm" "-rf" path)))

(define (write-file! path text)
  (call-with-output-file path
    (lambda (port) (display text port))))

(define (with-directory directory thunk)
  "Call THUNK with DIRECTORY as the current directory, then return."
  (let ((previous (getcwd)))
    (dynamic-wind
     (lambda () (chdir directory))
     thunk
     (lambda () (chdir previous)))))

(define (write-config! directory text)
  "Write TEXT as the JSON configuration file in DIRECTORY."
  (write-file! (format #f "~a/.mutastructura.json" directory) text))

(define (write-config-named! directory name text)
  "Write TEXT as the named configuration file NAME in DIRECTORY."
  (write-file! (format #f "~a/~a" directory name) text))

(define config-file-names
  '(".mutastructura.json" ".mutastructura.yaml" ".mutastructura.yml"
    ".mutastructura.toml" ".mutastructura.scm"))

(define (remove-config-files! directory)
  (for-each (lambda (name)
              (let ((path (format #f "~a/~a" directory name)))
                (when (file-exists? path) (delete-file path))))
            config-file-names))

(define (run-main args)
  "The whole output MAIN writes for ARGS, whose first word is the command."
  (with-output-to-string
    (lambda ()
      (main #:args (cons "mutastructura"
                         (cons "--command" args))))))

(define (run-main-capture args)
  "Run MAIN and answer its exit status, stdout and stderr."
  (let* ((err (open-output-string))
         (status 0)
         (out (with-output-to-string
                (lambda ()
                  (parameterize ((current-error-port err))
                    (set! status
                          (catch 'quit
                            (lambda ()
                              (main #:args (cons "mutastructura"
                                                 (cons "--command" args)))
                              0)
                            (lambda thrown
                              (cond ((and (pair? thrown)
                                          (number? (car thrown)))
                                     (car thrown))
                                    ((and (pair? thrown) (pair? (cdr thrown))
                                          (number? (cadr thrown)))
                                     (cadr thrown))
                                    (else 1))))))))))
    (list (cons 'exit status)
          (cons 'out out)
          (cons 'err (get-output-string err)))))

(define (sqlite-values db sql)
  "The first column of every row SQL returns, as strings."
  (let* ((spec (parse-connection-url (format #f "sqlite3://~a" db)
                                     #:engine (parse-engine "sqlite3")))
         (session (sql-open-session spec #:options '((ensure-history? . #f)))))
    (dynamic-wind
     (lambda () #t)
     (lambda ()
       (map (lambda (row) (format #f "~a" (cdr (car row))))
            (fetch-sql-rows (sql-session-db session) sql)))
     (lambda () (sql-close! session)))))

(define (output-for tag files preloads)
  "Run `migrate' for a directory holding FILES, with PRELOADS already in the ledger.

FILES is a list of `(file-name . sql)' pairs, and PRELOADS names the files whose
rows the ledger already holds."
  (let* ((dir (scratch-directory tag))
         (db (format #f "~a/app.db" dir))
         (migrations (format #f "~a/migrations" dir)))
    (mkdir migrations)
    (for-each (lambda (pair)
                (write-file! (format #f "~a/~a" migrations (car pair)) (cdr pair)))
              files)
    (dynamic-wind
     (lambda () #t)
     (lambda ()
       (when (pair? preloads)
         (let* ((spec (parse-connection-url (format #f "sqlite3://~a" db)
                                            #:engine (parse-engine "sqlite3")))
                (session (sql-open-session spec #:options '())))
           (dynamic-wind
            (lambda () #t)
            (lambda ()
              (for-each (lambda (name)
                          (let* ((path (format #f "~a/~a" migrations name))
                                 (file (migration-file path)))
                            (sql-record! session
                                         (list (cons 'name (migration-name file))
                                               (cons 'checksum (file-sha256 path))
                                               (cons 'description (migration-description file))
                                               (cons 'kind (migration-kind file))
                                               (cons 'execution-time 1)
                                               (cons 'success #t)))))
                        preloads)
              (sql-record! session
                           (list (cons 'name "mutastructura-init.sql")
                                 (cons 'checksum "boot")
                                 (cons 'description "mutastructura-init")
                                 (cons 'kind 'versioned)
                                 (cons 'execution-time 0)
                                 (cons 'success #t))))
            (lambda () (sql-close! session)))))
       (run-main (list "migrate" "-m" migrations "-c" db "-d" "sqlite3")))
     (lambda () (cleanup-directory! dir)))))

(define (contains? haystack needle)
  (and haystack (string-contains haystack needle) #t))

(define (count-occurrences haystack needle)
  "How many times NEEDLE appears in HAYSTACK."
  (let loop ((start 0) (count 0))
    (let ((at (string-contains haystack needle start)))
      (if at
          (loop (+ at (string-length needle)) (+ count 1))
          count))))

(define (passed? result)
  (and (pair? result)
       (eq? #t (assoc-ref result 'assertion-successful))))

(define (verdict vc results)
  "The result a case ends on, given the RESULTS of its assertions."
  (let ((failed (filter (lambda (result) (not (passed? result))) results)))
    (if (null? failed)
        (car (reverse results))
        ((assert-true #f #:name "an earlier assertion in this case failed") vc))))

;;; ---------------------------------------------------------------------------
;;; The cases
;;; ---------------------------------------------------------------------------

(define (bootstrap-row-case vc)
  "A ledger with the bootstrap row still applies a newer migration."
  (verdict
   vc
   (let ((out (output-for "bootstrap"
                          '(("2026-01-01_00:00:00_init.sql"
                             . "CREATE TABLE t (id INTEGER);\n")
                            ("2026-02-01_00:00:00_add.sql"
                             . "CREATE TABLE added (note TEXT);\n"))
                          '("2026-01-01_00:00:00_init.sql"))))
     (list
      ((assert-true (contains? out "MIGRATIONS COMPLETED SUCCESSFULLY")
                    #:name "the newer migration runs")
       vc)
      ((assert-false (contains? out "NOTHING TO DO")
                     #:name "and the run does not say there is nothing to do")
       vc)))))

(define (held-back-case vc)
  "A pending migration held back as superseded is reported, not ignored."
  (verdict
   vc
   (let ((out (output-for "held-back"
                          '(("2026-01-01_00:00:00_old.sql"
                             . "CREATE TABLE old (id INTEGER);\n")
                            ("2026-03-01_00:00:00_later.sql"
                             . "CREATE TABLE later (id INTEGER);\n"))
                          '("2026-03-01_00:00:00_later.sql"))))
     (list
      ((assert-true (contains? out "--out-of-order")
                    #:name "it names the flag that would apply it")
       vc)
      ((assert-true (contains? out "2026-01-01_00:00:00_old.sql")
                    #:name "and the migration that was held back")
       vc)
      ((assert-false (contains? out "NOTHING TO DO")
                     #:name "and it does not claim there is nothing to do")
       vc)))))

(define (sql-output-case vc)
  "--sql prints executable SQL and needs no connection."
  (verdict
   vc
   (let* ((dir (scratch-directory "sql"))
          (migrations (format #f "~a/migrations" dir))
          (hooks (format #f "~a/hooks" migrations)))
     (mkdir migrations)
     (mkdir hooks)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE ${name} (id INTEGER);\n")
        (write-file! (format #f "~a/2026-02-01_00:00:00_add.sql" migrations)
                     "CREATE INDEX idx ON ${name} (id);\n")
        (write-file! (format #f "~a/before-migrate.sql" hooks)
                     "CREATE TABLE hook_before (id INTEGER);\n")
        (write-file! (format #f "~a/after-each.sql" hooks)
                     "INSERT INTO audit VALUES ('each');\n")
        (let ((out (run-main (list "migrate" "--sql" "-m" migrations
                                   "-d" "sqlite3" "--placeholder" "name=app"))))
          (list
           ((assert-true (contains? out "CREATE TABLE app (id INTEGER);")
                         #:name "the first statement is printed whole, with its `;`")
            vc)
           ((assert-true (contains? out "CREATE INDEX idx ON app (id);")
                         #:name "and the second migration follows")
            vc)
           ((assert-true (contains? out
                                    "-- migration: 2026-01-01_00:00:00_init.sql")
                         #:name "each block names its migration")
            vc)
           ((assert-true (contains? out "-- hook: before-migrate.sql")
                         #:name "the before-migrate hook is printed too")
            vc)
           ((assert-true (contains? out "CREATE TABLE hook_before (id INTEGER);")
                         #:name "with its statements and placeholders")
            vc)
           ((assert-equal #:expect 2
                          #:got (count-occurrences out "INSERT INTO audit VALUES ('each');")
                          #:name "and after-each appears around both migrations")
            vc)
           ((assert-false (contains? out "MUTASTRUCTURA: Schema Migrations")
                          #:name "the banner is suppressed")
            vc))))
      (lambda () (cleanup-directory! dir))))))

(define (json-status-case vc)
  "status --format json prints only a JSON document."
  (verdict
   vc
   (let* ((dir (scratch-directory "json"))
          (migrations (format #f "~a/migrations" dir))
          (db (format #f "~a/app.db" dir)))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE t (id INTEGER);\n")
        (let* ((out (run-main (list "status" "--format" "json"
                                    "-m" migrations "-c" db "-d" "sqlite3")))
               (decoded (json->scm (open-input-string out)))
               (migrations-json (cdr (assoc "migrations" decoded))))
          (list
           ((assert-equal #:expect 1 #:got (vector-length migrations-json)
                          #:name "the document is valid JSON with one migration")
            vc)
           ((assert-equal #:expect "pending"
                          #:got (cdr (assoc "state" (vector-ref migrations-json 0)))
                          #:name "and says what its state is")
            vc)
           ((assert-false (contains? out "MUTASTRUCTURA")
                          #:name "nothing but JSON is printed")
            vc))))
      (lambda () (cleanup-directory! dir))))))

(define (baseline-case vc)
  "baseline records state without running SQL, and --dry-run writes nothing."
  (verdict
   vc
   (let* ((dir (scratch-directory "baseline"))
          (migrations (format #f "~a/migrations" dir))
          (db (format #f "~a/app.db" dir)))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE t (id INTEGER);\n")
        (write-file! (format #f "~a/2026-02-01_00:00:00_more.sql" migrations)
                     "CREATE TABLE more (id INTEGER);\n")
        (let* ((dry (run-main (list "baseline" "--dry-run" "-m" migrations
                                    "-c" db "-d" "sqlite3"
                                    "--target" "2026-01-01")))
               (out (run-main (list "baseline" "-m" migrations
                                    "-c" db "-d" "sqlite3"
                                    "--target" "2026-01-01"))))
          (list
           ((assert-true (contains? dry "2026-01-01_00:00:00_init.sql")
                         #:name "the dry run names the row")
            vc)
           ((assert-false (contains? dry "2026-02-01_00:00:00_more.sql")
                          #:name "and leaves what is above the version out")
            vc)
           ((assert-true (contains? dry "WOULD BASELINE")
                         #:name "and says it wrote nothing")
            vc)
           ((assert-true (contains? out "BASELINED 1")
                         #:name "the real run records one migration")
            vc)
           ((assert-true (contains? out "does not verify")
                         #:name "and says the schema was not verified")
            vc))))
      (lambda () (cleanup-directory! dir))))))

(define (lint-case vc)
  "lint checks the directory without a connection."
  (verdict
   vc
   (let* ((dir (scratch-directory "lint"))
          (migrations (format #f "~a/migrations" dir)))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE t (id INTEGER);\n")
        (let ((out (run-main (list "lint" "-m" migrations "-d" "sqlite3"))))
          (list
           ((assert-true (contains? out "LINT PASSED")
                         #:name "a healthy directory passes")
            vc))))
      (lambda () (cleanup-directory! dir))))))

(define (hooks-case vc)
  "SQL hooks run around a migration, take placeholders, and stay out of the ledger."
  (verdict
   vc
   (let* ((dir (scratch-directory "hooks"))
          (migrations (format #f "~a/migrations" dir))
          (hooks (format #f "~a/hooks" migrations))
          (db (format #f "~a/app.db" dir)))
     (mkdir migrations)
     (mkdir hooks)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE items (id INTEGER);\n")
        (write-file! (format #f "~a/before-migrate.sql" hooks)
                     "CREATE TABLE hook_log (event TEXT);\n")
        (write-file! (format #f "~a/before-each.sql" hooks)
                     "INSERT INTO hook_log VALUES ('before:${tag}');\n")
        (write-file! (format #f "~a/after-each.sql" hooks)
                     "INSERT INTO hook_log VALUES ('after');\n")
        (write-file! (format #f "~a/after-migrate.sql" hooks)
                     "INSERT INTO hook_log VALUES ('done');\n")
        (write-file! (format #f "~a/after-clean.sql" hooks)
                     "CREATE TABLE clean_log (event TEXT);\nINSERT INTO clean_log VALUES ('cleaned');\n")
        (let* ((out (run-main (list "migrate" "-m" migrations "-c" db
                                    "-d" "sqlite3"
                                    "--placeholder" "tag=run")))
               (events (sqlite-values db "SELECT event FROM hook_log ORDER BY rowid"))
               (names (sqlite-values db "SELECT name FROM migrations_history ORDER BY id"))
               (clean-out (run-main (list "clean" "-m" migrations "-c" db
                                          "-d" "sqlite3")))
               (clean-events (sqlite-values db "SELECT event FROM clean_log"))
               (tables (sqlite-values db
                                      "SELECT name FROM sqlite_master WHERE type = 'table'")))
          (list
           ((assert-true (contains? out "MIGRATIONS COMPLETED SUCCESSFULLY")
                         #:name "the run finishes")
            vc)
           ((assert-equal #:expect '("before:run" "after" "done")
                          #:got events
                          #:name "the hooks ran in order with the placeholder substituted")
            vc)
           ((assert-equal #:expect '("2026-01-01_00:00:00_init.sql")
                          #:got names
                          #:name "a hook is never recorded as a migration")
            vc)
           ((assert-true (contains? clean-out "THE DATABASE IS CLEAN")
                         #:name "clean finishes")
            vc)
           ((assert-equal #:expect '("cleaned") #:got clean-events
                          #:name "after-clean ran after the schema was dropped")
            vc)
           ((assert-false (member "items" tables)
                          #:name "and the migration's table is gone")
            vc))))
      (lambda () (cleanup-directory! dir))))))

(define (hook-failure-case vc)
  "A failed hook aborts the run and rolls the migration back."
  (verdict
   vc
   (let* ((dir (scratch-directory "hook-fail"))
          (migrations (format #f "~a/migrations" dir))
          (hooks (format #f "~a/hooks" migrations))
          (db (format #f "~a/app.db" dir)))
     (mkdir migrations)
     (mkdir hooks)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE items (id INTEGER);\n")
        (write-file! (format #f "~a/before-migrate.sql" hooks)
                     "THIS IS NOT SQL;\n")
        (let* ((result (run-main-capture (list "migrate" "-m" migrations
                                                "-c" db "-d" "sqlite3")))
               (tables (sqlite-values db "SELECT name FROM sqlite_master WHERE type = 'table'")))
          (list
           ((assert-equal #:expect 1 #:got (assq-ref result 'exit)
                          #:name "the command exits 1")
            vc)
           ((assert-true (contains? (assq-ref result 'err) "before-migrate.sql")
                         #:name "and names the hook that failed")
            vc)
           ((assert-false (member "items" tables)
                          #:name "the migration was rolled back")
            vc))))
      (lambda () (cleanup-directory! dir))))))

(define (explicit-hooks-case vc)
  "--hooks DIR reads hooks from elsewhere and refuses a missing directory."
  (verdict
   vc
   (let* ((dir (scratch-directory "explicit-hooks"))
          (migrations (format #f "~a/migrations" dir))
          (hooks (format #f "~a/hooks-elsewhere" dir))
          (db (format #f "~a/app.db" dir)))
     (mkdir migrations)
     (mkdir hooks)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE items (id INTEGER);\n")
        (write-file! (format #f "~a/before-migrate.sql" hooks)
                     "CREATE TABLE explicit_hook (id INTEGER);\n")
        (let* ((out (run-main (list "migrate" "-m" migrations "-c" db
                                    "-d" "sqlite3" "--hooks" hooks)))
               (tables (sqlite-values db
                                      "SELECT name FROM sqlite_master WHERE type = 'table'"))
               (bad (run-main-capture (list "migrate" "-m" migrations "-c" db
                                            "-d" "sqlite3" "--hooks"
                                            (format #f "~a/nope" dir)))))
          (list
           ((assert-true (contains? out "MIGRATIONS COMPLETED SUCCESSFULLY")
                         #:name "the run finishes")
            vc)
           ((assert-true (and (member "explicit_hook" tables) #t)
                         #:name "the hook from the named directory ran")
            vc)
           ((assert-equal #:expect 1 #:got (assq-ref bad 'exit)
                          #:name "a missing hooks directory exits 1")
            vc)
           ((assert-true (contains? (assq-ref bad 'err) "--hooks")
                         #:name "and the message names the option")
            vc))))
      (lambda () (cleanup-directory! dir))))))

(define (lock-timeout-case vc)
  "--lock-timeout is accepted on a real run and refuses a bad value."
  (verdict
   vc
   (let* ((dir (scratch-directory "lock-timeout"))
          (migrations (format #f "~a/migrations" dir))
          (db (format #f "~a/app.db" dir)))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE t (id INTEGER);\n")
        (let ((out (run-main (list "migrate" "-m" migrations "-c" db
                                   "-d" "sqlite3" "--lock-timeout" "1")))
              (bad (run-main-capture (list "migrate" "-m" migrations "-c" db
                                           "-d" "sqlite3" "--lock-timeout" "-1"))))
          (list
           ((assert-true (contains? out "MIGRATIONS COMPLETED SUCCESSFULLY")
                         #:name "a non-negative timeout lets the run proceed")
            vc)
           ((assert-equal #:expect 1 #:got (assq-ref bad 'exit)
                          #:name "a negative timeout is refused")
            vc)
           ((assert-true (contains? (assq-ref bad 'err) "--lock-timeout")
                         #:name "and the message names the option")
            vc))))
      (lambda () (cleanup-directory! dir))))))

(define (status-and-validate-case vc)
  "Human status and validate work in both modes and report errors cleanly."
  (verdict
   vc
   (let* ((dir (scratch-directory "status"))
          (migrations (format #f "~a/migrations" dir))
          (migration (format #f "~a/2026-01-01_00:00:00_init.sql" migrations))
          (db (format #f "~a/app.db" dir)))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! migration "CREATE TABLE t (id INTEGER);\n")
        (run-main (list "migrate" "-m" migrations "-c" db "-d" "sqlite3"))
        (let* ((status (run-main-capture (list "status" "-m" migrations
                                                  "-c" db "-d" "sqlite3")))
               (validate-ok (run-main-capture (list "validate" "-m" migrations
                                                     "-c" db "-d" "sqlite3"))))
          (write-file! migration "CREATE TABLE t (id INTEGER, note TEXT);\n")
          (let* ((validate-bad (run-main-capture (list "validate" "-m" migrations
                                                      "-c" db "-d" "sqlite3")))
                 (json-bad (run-main-capture (list "validate" "--format" "json"
                                                    "-m" migrations
                                                    "-c" db "-d" "sqlite3")))
                 (decoded (json->scm (open-input-string (assq-ref json-bad 'out)))))
            (list
             ((assert-equal #:expect 0 #:got (assq-ref status 'exit)
                            #:name "human status exits 0")
              vc)
             ((assert-true (contains? (assq-ref status 'out) "NO PROBLEMS FOUND")
                           #:name "and prints the human report")
              vc)
             ((assert-equal #:expect 0 #:got (assq-ref validate-ok 'exit)
                            #:name "healthy validate exits 0")
              vc)
             ((assert-true (contains? (assq-ref validate-ok 'out) "VALIDATION PASSED")
                           #:name "and says it passed")
              vc)
             ((assert-equal #:expect 1 #:got (assq-ref validate-bad 'exit)
                            #:name "a changed file makes validate exit 1")
              vc)
             ((assert-true (contains? (assq-ref validate-bad 'err)
                                      "validation failed")
                           #:name "with the validation error, not a backtrace")
              vc)
             ((assert-equal #:expect 1 #:got (assq-ref json-bad 'exit)
                            #:name "JSON validate still exits 1")
              vc)
             ((assert-true (> (vector-length (cdr (assoc "problems" decoded))) 0)
                           #:name "and prints a JSON document with problems")
              vc)
             ((assert-false (contains? (assq-ref json-bad 'out) "MIGRATION STATUS")
                            #:name "without human text")
              vc)))))
      (lambda () (cleanup-directory! dir))))))

(define (option-error-case vc)
  "Missing -m and an unknown --format give errors, not Guile backtraces."
  (verdict
   vc
   (let* ((dir (scratch-directory "options"))
          (migrations (format #f "~a/migrations" dir))
          (db (format #f "~a/app.db" dir)))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (let ((no-m (run-main-capture (list "migrate" "-c" db "-d" "sqlite3")))
              (bad-format (run-main-capture (list "status" "-m" migrations
                                                   "-c" db "-d" "sqlite3"
                                                   "--format" "xml"))))
          (list
           ((assert-equal #:expect 1 #:got (assq-ref no-m 'exit)
                          #:name "missing --migrations exits 1")
            vc)
           ((assert-true (contains? (assq-ref no-m 'err) "--migrations")
                         #:name "and names the option")
            vc)
           ((assert-false (contains? (assq-ref no-m 'err) "Wrong type")
                          #:name "without a Scheme backtrace")
            vc)
           ((assert-equal #:expect 1 #:got (assq-ref bad-format 'exit)
                          #:name "an unknown --format exits 1")
            vc)
           ((assert-true (contains? (assq-ref bad-format 'err)
                                    "unknown --format xml")
                         #:name "and names the format")
            vc))))
      (lambda () (cleanup-directory! dir))))))

(define (custom-name-case vc)
  "A ledger row outside the dated conventions is still a real migration."
  (verdict
   vc
   (let* ((dir (scratch-directory "custom-name"))
          (migrations (format #f "~a/migrations" dir))
          (migration (format #f "~a/create_users.sql" migrations))
          (db (format #f "~a/app.db" dir)))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! migration "CREATE TABLE users (id INTEGER);\n")
        (run-main (list "migrate" "-m" migrations "-c" db "-d" "sqlite3"))
        (system* "rm" "-f" migration)
        (let ((status (run-main-capture (list "status" "-m" migrations
                                              "-c" db "-d" "sqlite3")))
              (validate (run-main-capture (list "validate" "-m" migrations
                                                "-c" db "-d" "sqlite3"))))
          (list
           ((assert-true (contains? (assq-ref status 'out) "create_users.sql")
                         #:name "status still reports the vanished file")
            vc)
           ((assert-true (contains? (assq-ref status 'out) "missing")
                         #:name "as missing")
            vc)
           ((assert-equal #:expect 1 #:got (assq-ref validate 'exit)
                          #:name "validate refuses")
            vc))))
      (lambda () (cleanup-directory! dir))))))

(define (seconds-between a b)
  (let ((now b))
    (+ (- (car now) (car a))
       (/ (- (cdr now) (cdr a)) 1000000.0))))

(define (sqlite-lock-timeout-case vc)
  "--lock-timeout bounds SQLite's wait even before the ledger exists."
  (verdict
   vc
   (let* ((dir (scratch-directory "sqlite-lock"))
          (migrations (format #f "~a/migrations" dir))
          (db (format #f "~a/locked.db" dir)))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE t (id INTEGER);\n")
        (let* ((spec (parse-connection-url (format #f "sqlite3://~a" db)
                                           #:engine (parse-engine "sqlite3")))
               (holder (sql-open-session spec #:options '((ensure-history? . #f)))))
          (dynamic-wind
           (lambda () #t)
           (lambda ()
             (execute-sql! (sql-session-db holder) "BEGIN IMMEDIATE"
                           #:context "holding a write lock in the test")
             (let* ((started (gettimeofday))
                    (result (run-main-capture (list "migrate" "-m" migrations
                                                    "-c" db "-d" "sqlite3"
                                                    "--lock-timeout" "1")))
                    (elapsed (seconds-between started (gettimeofday))))
               (list
                ((assert-equal #:expect 1 #:got (assq-ref result 'exit)
                               #:name "a locked database exits 1")
                 vc)
                ((assert-true (>= elapsed 0.8)
                              #:name "after waiting about the requested second")
                 vc)
                ((assert-true (contains? (assq-ref result 'err) "locked")
                              #:name "and the driver's message says it is locked")
                 vc))))
           (lambda () (sql-close! holder)))))
      (lambda () (cleanup-directory! dir))))))

(define (config-file-case vc)
  "A config file in the working directory supplies database, connection, migrations and resources."
  (verdict
   vc
   (let* ((dir (scratch-directory "config"))
          (migrations (format #f "~a/migrations" dir))
          (db (format #f "~a/app.db" dir))
          (resources (format #f "~a/resources" dir)))
     (mkdir migrations)
     (mkdir resources)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE from_config (id INTEGER);\n")
        (write-file! (format #f "~a/help.txt" resources)
                     "CONFIG HELP MARKER\n")
        (write-config! dir
                       (format #f "{\"database\":\"sqlite3\",\"connection\":\"~a\",\"migrations\":\"~a\",\"resources\":\"~a\"}\n"
                               db migrations resources))
        (with-directory
         dir
         (lambda ()
           (let* ((migrate (run-main-capture (list "migrate")))
                  (help (run-main (list "help")))
                  (tables (sqlite-values
                           db
                           "SELECT name FROM sqlite_master WHERE type = 'table'")))
             (list
              ((assert-equal #:expect 0 #:got (assq-ref migrate 'exit)
                             #:name "migrate with no -m, -c or -d exits 0")
               vc)
              ((assert-true (contains? (assq-ref migrate 'out)
                                       "MIGRATIONS COMPLETED SUCCESSFULLY")
                            #:name "and applies the migrations named by the config file")
               vc)
              ((assert-true (and (member "from_config" tables) #t)
                            #:name "creating the configured migration's table")
               vc)
              ((assert-true (contains? help "CONFIG HELP MARKER")
                            #:name "and resources from the config file provide the help text")
               vc))))))
      (lambda () (cleanup-directory! dir))))))

(define (config-precedence-case vc)
  "Command-line flags take precedence over the configuration file."
  (verdict
   vc
   (let* ((dir (scratch-directory "config-precedence"))
          (config-migrations (format #f "~a/config-migrations" dir))
          (flag-migrations (format #f "~a/flag-migrations" dir))
          (flag-db (format #f "~a/flag.db" dir))
          (partial-db (format #f "~a/partial.db" dir))
          (config-resources (format #f "~a/config-resources" dir))
          (flag-resources (format #f "~a/flag-resources" dir)))
     (mkdir config-migrations)
     (mkdir flag-migrations)
     (mkdir config-resources)
     (mkdir flag-resources)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_config.sql" config-migrations)
                     "CREATE TABLE from_config (id INTEGER);\n")
        (write-file! (format #f "~a/2026-01-01_00:00:00_flag.sql" flag-migrations)
                     "CREATE TABLE from_flag (id INTEGER);\n")
        (write-file! (format #f "~a/help.txt" config-resources)
                     "CONFIG HELP MARKER\n")
        (write-file! (format #f "~a/help.txt" flag-resources)
                     "FLAG HELP MARKER\n")
        (write-config! dir
                       (format #f "{\"database\":\"mysql\",\"connection\":\"unused:connection:dsn\",\"migrations\":\"~a\",\"resources\":\"~a\"}\n"
                               config-migrations config-resources))
        (with-directory
         dir
         (lambda ()
           (let* ((help (run-main (list "help" "--resources" flag-resources)))
                  (migrate (run-main-capture
                            (list "migrate" "-d" "sqlite3" "-c" flag-db
                                  "-m" flag-migrations)))
                  (tables (sqlite-values
                           flag-db
                           "SELECT name FROM sqlite_master WHERE type = 'table'")))
             ;; The next config uses sqlite3: -m overrides only the migration
             ;; directory, while database and connection come from the file.
             (write-config! dir
                            (format #f "{\"database\":\"sqlite3\",\"connection\":\"~a\",\"migrations\":\"~a\"}\n"
                                    partial-db config-migrations))
             (let* ((partial (run-main-capture (list "migrate" "-m" flag-migrations)))
                    (partial-tables
                     (sqlite-values
                      partial-db
                      "SELECT name FROM sqlite_master WHERE type = 'table'")))
               (list
                ((assert-true (and (contains? help "FLAG HELP MARKER")
                                   (not (contains? help "CONFIG HELP MARKER")))
                              #:name "-r overrides the configured resources directory")
                 vc)
                ((assert-equal #:expect 0 #:got (assq-ref migrate 'exit)
                               #:name "-d, -c and -m override the config file")
                 vc)
                ((assert-true (and (member "from_flag" tables) #t)
                              #:name "using the flag migration directory and database")
                 vc)
                ((assert-false (member "from_config" tables)
                               #:name "not the config file's migration directory")
                 vc)
                ((assert-equal #:expect 0 #:got (assq-ref partial 'exit)
                               #:name "-m overrides migrations while the config still supplies -d and -c")
                 vc)
                ((assert-true (and (member "from_flag" partial-tables) #t)
                              #:name "using the flag migrations with the configured database")
                 vc)
                ((assert-false (member "from_config" partial-tables)
                               #:name "and not the configured migration directory")
                 vc)))))))
      (lambda () (cleanup-directory! dir))))))

(define (config-environment-case vc)
  "A connection written as ${NAME} in the config file is read from the environment."
  (verdict
   vc
   (let* ((dir (scratch-directory "config-env"))
          (migrations (format #f "~a/migrations" dir))
          (db (format #f "~a/env.db" dir))
          (override-db (format #f "~a/override.db" dir))
          (variable "MUTASTRUCTURA_TEST_CONFIG_DB")
          (previous (getenv variable)))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE from_env (id INTEGER);\n")
        (write-config! dir
                       (format #f "{\"database\":\"sqlite3\",\"connection\":\"${~a}\",\"migrations\":\"migrations\"}\n"
                               variable))
        (with-directory
         dir
         (lambda ()
           (setenv variable db)
           (let ((ok (run-main-capture (list "migrate"))))
             (unsetenv variable)
             (let* ((missing (run-main-capture (list "status")))
                    (tables (sqlite-values
                             db
                             "SELECT name FROM sqlite_master WHERE type = 'table'"))
                    (override (run-main-capture (list "migrate" "-c" override-db)))
                    (override-tables
                     (sqlite-values
                      override-db
                      "SELECT name FROM sqlite_master WHERE type = 'table'"))
                    (lint (run-main-capture (list "lint")))
                    (sql (run-main-capture (list "migrate" "--sql"))))
               (list
                ((assert-equal #:expect 0 #:got (assq-ref ok 'exit)
                               #:name "the configured environment variable supplies the connection")
                 vc)
                ((assert-true (and (member "from_env" tables) #t)
                              #:name "and the relative migrations path resolves from the working directory")
                 vc)
                ((assert-equal #:expect 1 #:got (assq-ref missing 'exit)
                               #:name "an unset environment variable exits 1")
                 vc)
                ((assert-true (and (contains? (assq-ref missing 'err) variable)
                                   (contains? (assq-ref missing 'err) "connection"))
                              #:name "and the error names the variable and the key")
                 vc)
                ((assert-equal #:expect 0 #:got (assq-ref override 'exit)
                               #:name "-c overrides the environment reference without reading it")
                 vc)
                ((assert-true (and (member "from_env" override-tables) #t)
                              #:name "and applies the migration to the flag connection")
                 vc)
                ((assert-equal #:expect 0 #:got (assq-ref lint 'exit)
                               #:name "lint does not need the configured connection variable")
                 vc)
                ((assert-true (contains? (assq-ref lint 'out) "LINT PASSED")
                              #:name "and passes with the variable unset")
                 vc)
                ((assert-equal #:expect 0 #:got (assq-ref sql 'exit)
                               #:name "migrate --sql does not need the configured connection variable")
                 vc)
                ((assert-true (contains? (assq-ref sql 'out) "CREATE TABLE from_env")
                              #:name "and prints the migration")
                 vc)))))))
      (lambda ()
        (if previous
            (setenv variable previous)
            (unsetenv variable)))))))

(define (config-error-case vc)
  "A malformed configuration file and its unknown keys fail cleanly."
  (verdict
   vc
   (let ((dir (scratch-directory "config-error")))
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (with-directory
         dir
         (lambda ()
           (write-config! dir "{ not json\n")
           (let ((malformed (run-main-capture (list "status"))))
             (write-config! dir
                            "{\"database\":\"sqlite3\",\"databse\":\"sqlite3\"}\n")
             (let ((unknown (run-main-capture (list "status"))))
               (write-config! dir "{\"database\": 3}\n")
               (let ((wrong-type (run-main-capture (list "status"))))
                 (write-config! dir
                                "{\"database\":\"sqlite3\",\"database\":\"sqlite3\"}\n")
                 (let ((duplicate (run-main-capture (list "status"))))
                   (list
                    ((assert-equal #:expect 1 #:got (assq-ref malformed 'exit)
                                   #:name "malformed JSON exits 1")
                     vc)
                    ((assert-true (and (contains? (assq-ref malformed 'err)
                                                  ".mutastructura.json")
                                       (contains? (assq-ref malformed 'err) "JSON"))
                                  #:name "and names the config file and the format")
                     vc)
                    ((assert-equal #:expect 1 #:got (assq-ref unknown 'exit)
                                   #:name "an unknown key exits 1")
                     vc)
                    ((assert-true (and (contains? (assq-ref unknown 'err) "databse")
                                       (contains? (assq-ref unknown 'err) "unknown key"))
                                  #:name "and names the unknown key")
                     vc)
                    ((assert-equal #:expect 1 #:got (assq-ref wrong-type 'exit)
                                   #:name "a non-string value exits 1")
                     vc)
                    ((assert-true (and (contains? (assq-ref wrong-type 'err) "database")
                                       (contains? (assq-ref wrong-type 'err) "string"))
                                  #:name "and says the value must be a string")
                     vc)
                    ((assert-equal #:expect 1 #:got (assq-ref duplicate 'exit)
                                   #:name "a duplicate key exits 1")
                     vc)
                    ((assert-true (and (contains? (assq-ref duplicate 'err)
                                                  "duplicate key")
                                       (contains? (assq-ref duplicate 'err) "database"))
                                  #:name "and names the repeated key")
                     vc)))))))))
      (lambda () (cleanup-directory! dir))))))

(define (config-formats-case vc)
  "JSON, YAML, TOML and Scheme configuration files all run the configured migration."
  (verdict
   vc
   (let* ((dir (scratch-directory "config-formats"))
          (migrations (format #f "~a/migrations" dir)))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE configured (id INTEGER);\n")
        (with-directory
         dir
         (lambda ()
           (let loop ((formats
                       (list
                        (list ".mutastructura.json" "json")
                        (list ".mutastructura.yaml" "yaml")
                        (list ".mutastructura.yml" "yml")
                        (list ".mutastructura.toml" "toml")
                        (list ".mutastructura.scm" "scheme")))
                      (results '()))
             (if (null? formats)
                 (reverse results)
                 (let* ((entry (car formats))
                        (name (car entry))
                        (tag (cadr entry))
                        (db (format #f "~a/~a.db" dir tag))
                        (config
                         (cond
                          ((string=? tag "json")
                           (format #f "{\"database\":\"sqlite3\",\"connection\":\"~a\",\"migrations\":\"~a\"}\n"
                                   db migrations))
                          ((string-suffix? ".yaml" name)
                           (format #f "# YAML config\ndatabase: sqlite3\nconnection: \"~a\"\nmigrations: ~a\n"
                                   db migrations))
                          ((string-suffix? ".yml" name)
                           (format #f "database: sqlite3\nconnection: ~a\nmigrations: ~a\n"
                                   db migrations))
                          ((string-suffix? ".toml" name)
                           (format #f "# TOML config\ndatabase = \"sqlite3\"\nconnection = \"~a\"\nmigrations = '~a'\n"
                                   db migrations))
                          (else
                           (format #f ";; Scheme config\n'((database \"sqlite3\")\n  (connection \"~a\")\n  (migrations . \"~a\"))\n"
                                   db migrations)))))
                   (remove-config-files! dir)
                   (write-config-named! dir name config)
                   (let* ((run (run-main-capture (list "migrate")))
                          (tables (sqlite-values
                                   db
                                   "SELECT name FROM sqlite_master WHERE type = 'table'"))
                          (next
                           (append
                            results
                            (list
                             ((assert-equal #:expect 0 #:got (assq-ref run 'exit)
                                            #:name (format #f "~a config runs migrate" name))
                              vc)
                             ((assert-true (and (member "configured" tables) #t)
                                           #:name (format #f "~a config applied the configured migration" name))
                              vc)))))
                     (loop (cdr formats) next))))))))
      (lambda () (cleanup-directory! dir))))))

(define (config-format-error-case vc)
  "More than one configuration file and malformed YAML, TOML or Scheme fail cleanly."
  (verdict
   vc
   (let* ((dir (scratch-directory "config-format-error"))
          (marker (format #f "~a/side-effect" dir)))
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (with-directory
         dir
         (lambda ()
           (remove-config-files! dir)
           (write-config-named! dir ".mutastructura.json" "{\"database\":\"sqlite3\"}\n")
           (write-config-named! dir ".mutastructura.toml" "database = \"sqlite3\"\n")
           (let ((multiple (run-main-capture (list "status"))))
             (remove-config-files! dir)
             (write-config-named! dir ".mutastructura.yaml"
                                  "database: [sqlite3]\n")
             (let ((yaml (run-main-capture (list "status"))))
               (remove-config-files! dir)
               (write-config-named! dir ".mutastructura.toml"
                                    "database = sqlite3\n")
               (let ((toml (run-main-capture (list "status"))))
                 (remove-config-files! dir)
                 (write-config-named! dir ".mutastructura.scm"
                                      (format #f "'((database \"sqlite3\")\n  (connection (system \"touch ~a\")))\n" marker))
                 (let ((scheme (run-main-capture (list "status"))))
                   (list
                    ((assert-equal #:expect 1 #:got (assq-ref multiple 'exit)
                                   #:name "two configuration files exit 1")
                     vc)
                    ((assert-true (and (contains? (assq-ref multiple 'err)
                                                  ".mutastructura.json")
                                       (contains? (assq-ref multiple 'err)
                                                  ".mutastructura.toml")
                                       (contains? (assq-ref multiple 'err) "more than one"))
                                  #:name "and names both files")
                     vc)
                    ((assert-equal #:expect 1 #:got (assq-ref yaml 'exit)
                                   #:name "malformed YAML exits 1")
                     vc)
                    ((assert-true (and (contains? (assq-ref yaml 'err)
                                                  ".mutastructura.yaml")
                                       (contains? (assq-ref yaml 'err) "YAML"))
                                  #:name "and names the YAML file and format")
                     vc)
                    ((assert-equal #:expect 1 #:got (assq-ref toml 'exit)
                                   #:name "a non-string TOML value exits 1")
                     vc)
                    ((assert-true (and (contains? (assq-ref toml 'err)
                                                  ".mutastructura.toml")
                                       (contains? (assq-ref toml 'err) "TOML"))
                                  #:name "and names the TOML file and format")
                     vc)
                    ((assert-equal #:expect 1 #:got (assq-ref scheme 'exit)
                                   #:name "a Scheme procedure call in a value exits 1")
                     vc)
                    ((assert-true (and (contains? (assq-ref scheme 'err)
                                                  ".mutastructura.scm")
                                       (contains? (assq-ref scheme 'err) "Scheme"))
                                  #:name "and names the Scheme file and format")
                     vc)
                    ((assert-false (file-exists? marker)
                                  #:name "and never evaluates the file's Scheme")
                     vc)))))))))
      (lambda ()
        (remove-config-files! dir)
        (cleanup-directory! dir))))))

(define (config-escape-error-case vc)
  "A surrogate escape in a config string is a config error, not a crash."
  (verdict
   vc
   (let ((dir (scratch-directory "config-escape")))
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (with-directory
         dir
         (lambda ()
           (let ((bad (string-append "\"" "\\" "xD800;\"")))
             (let loop ((formats
                         (list
                          (list ".mutastructura.yaml" "YAML"
                                (string-append "database: sqlite3\nconnection: " bad "\n"))
                          (list ".mutastructura.toml" "TOML"
                                (string-append "database = \"sqlite3\"\nconnection = " bad "\n"))
                          (list ".mutastructura.scm" "Scheme"
                                (string-append "'((database \"sqlite3\") (connection " bad "))\n"))))
                        (results '()))
               (if (null? formats)
                   (reverse results)
                   (let* ((entry (car formats))
                          (name (car entry))
                          (label (cadr entry))
                          (text (caddr entry)))
                     (remove-config-files! dir)
                     (write-config-named! dir name text)
                     (let ((run (run-main-capture (list "status"))))
                       (loop
                        (cdr formats)
                        (append
                         results
                         (list
                          ((assert-equal #:expect 1 #:got (assq-ref run 'exit)
                                         #:name (format #f "~a surrogate escape exits 1" label))
                           vc)
                          ((assert-true (and (contains? (assq-ref run 'err) name)
                                             (contains? (assq-ref run 'err) label)
                                             (not (contains? (assq-ref run 'err)
                                                             "Backtrace")))
                                        #:name (format #f "~a names the file and format without a backtrace" label))
                           vc))))))))))))
      (lambda ()
        (remove-config-files! dir)
        (cleanup-directory! dir))))))

(define (config-yaml-indicator-case vc)
  "YAML anchors, aliases and tags are refused instead of becoming strings."
  (verdict
   vc
   (let ((dir (scratch-directory "config-yaml-indicator")))
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (with-directory
         dir
         (lambda ()
           (let loop ((cases
                       (list
                        (list "anchor"
                              "database: sqlite3\nconnection: &anchor ./app.db\n")
                        (list "alias"
                              "database: sqlite3\nconnection: *anchor\n")
                        (list "tag"
                              "database: !!str sqlite3\n")))
                      (results '()))
             (if (null? cases)
                 (reverse results)
                 (let ((case (car cases)))
                   (remove-config-files! dir)
                   (write-config-named! dir ".mutastructura.yaml" (cadr case))
                   (let ((run (run-main-capture (list "status"))))
                     (loop
                      (cdr cases)
                      (append
                       results
                       (list
                        ((assert-equal #:expect 1 #:got (assq-ref run 'exit)
                                       #:name (format #f "YAML ~a exits 1" (car case)))
                         vc)
                        ((assert-true (and (contains? (assq-ref run 'err)
                                                      ".mutastructura.yaml")
                                           (contains? (assq-ref run 'err) "YAML"))
                                      #:name (format #f "YAML ~a names the file and format" (car case)))
                         vc)))))))))))
      (lambda ()
        (remove-config-files! dir)
        (cleanup-directory! dir))))))

(define (spec)
  (veritas-run #:concurrent? #f
               #:shuffle? #f
               (suite "the command line"
                      #:concurrent? #f
                      (test "the bootstrap ledger row does not block a newer migration"
                            #:shuffle? #f
                            bootstrap-row-case)
                      (test "a held-back migration is reported as out of order"
                            #:shuffle? #f
                            held-back-case)
                      (test "--sql prints executable SQL without a connection"
                            #:shuffle? #f
                            sql-output-case)
                      (test "status --format json prints one JSON document"
                            #:shuffle? #f
                            json-status-case)
                      (test "human status and validate work and fail cleanly"
                            #:shuffle? #f
                            status-and-validate-case)
                      (test "option errors name the option instead of crashing"
                            #:shuffle? #f
                            option-error-case)
                      (test "a nonstandard migration name is still tracked"
                            #:shuffle? #f
                            custom-name-case)
                      (test "a configuration file supplies -m, -c, -d and -r"
                            #:shuffle? #f
                            config-file-case)
                      (test "command-line flags override the configuration file"
                            #:shuffle? #f
                            config-precedence-case)
                      (test "the configured connection can come from the environment"
                            #:shuffle? #f
                            config-environment-case)
                      (test "a bad configuration file fails cleanly"
                            #:shuffle? #f
                            config-error-case)
                      (test "configuration files may be JSON, YAML, TOML or Scheme"
                            #:shuffle? #f
                            config-formats-case)
                      (test "bad or conflicting configuration files fail cleanly"
                            #:shuffle? #f
                            config-format-error-case)
                      (test "bad escapes in configuration values fail cleanly"
                            #:shuffle? #f
                            config-escape-error-case)
                      (test "YAML anchors, aliases and tags are refused"
                            #:shuffle? #f
                            config-yaml-indicator-case)
                      (test "baseline records state and does not run SQL"
                            #:shuffle? #f
                            baseline-case)
                      (test "lint checks a directory without a connection"
                            #:shuffle? #f
                            lint-case)
                      (test "SQL hooks run around migrations and stay out of the ledger"
                            #:shuffle? #f
                            hooks-case)
                      (test "a failed hook aborts and rolls back the run"
                            #:shuffle? #f
                            hook-failure-case)
                      (test "--hooks reads a directory outside the migrations"
                            #:shuffle? #f
                            explicit-hooks-case)
                      (test "--lock-timeout is parsed and used on a real run"
                            #:shuffle? #f
                            lock-timeout-case)
                      (test "--lock-timeout waits for a locked SQLite database"
                            #:shuffle? #f
                            sqlite-lock-timeout-case))))

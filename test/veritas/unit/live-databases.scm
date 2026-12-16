;;; MUTASTRUCTURA - Relational Schema Migrations Powered by Lisp

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Optional live integration tests for PostgreSQL and MySQL/MariaDB.  They run
;; only when `MUTASTRUCTURA_TEST_POSTGRES_URL' or `MUTASTRUCTURA_TEST_MYSQL_URL'
;; points at a disposable database; without either variable the suites are
;; skipped, so the default unit run still needs no server.
;;
;; The database named by each URL must be empty and disposable: every case
;; drops its own tables and the `migrations_history' ledger before and after it
;; runs, and nothing else in that database is touched.

(define-module (veritas unit live-databases)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (veritas reporter)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (mutastructura mutastructura)
  #:use-module (mutastructura main)
  #:use-module (mutastructura persistence migration-runner)
  #:use-module (mutastructura persistence dialect)
  #:use-module (mutastructura persistence util)
  #:export (spec))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(define postgres-url
  (let ((value (getenv "MUTASTRUCTURA_TEST_POSTGRES_URL")))
    (and value (not (string=? value "")) value)))

(define mysql-url
  (let ((value (getenv "MUTASTRUCTURA_TEST_MYSQL_URL")))
    (and value (not (string=? value "")) value)))

(define live-tables
  '("migrations_history"
    "mt_live_hook_log"
    "mt_live_hook_items"
    "mt_live_baseline_one"
    "mt_live_baseline_two"
    "mt_live_lock_items"))

(define (scratch-directory tag)
  "A fresh directory under /tmp for one case."
  (let ((path (format #f "/tmp/mutastructura-live-~a-~a-~a" tag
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

(define (open-live-session engine url)
  "Open a session against URL for ENGINE without creating the ledger."
  (let* ((driver (parse-engine engine))
         (spec (parse-connection-url url #:engine driver)))
    (sql-open-session spec #:options '((ensure-history? . #f)))))

(define (reset-live-database! engine url)
  "Drop only the tables these live tests own, in any order."
  (let* ((driver (parse-engine engine))
         (session (open-live-session engine url)))
    (dynamic-wind
     (lambda () #t)
     (lambda ()
       (let ((db (sql-session-db session)))
         (for-each (lambda (table)
                     (execute-sql!
                      db
                      (format #f "DROP TABLE IF EXISTS ~a"
                              (dialect-quote-identifier driver table))
                      #:context
                      (format #f "dropping live test table ~a" table)))
                   live-tables)))
     (lambda () (sql-close! session)))))

(define (query-values engine url sql)
  "The first column of every row SQL returns, as strings."
  (let* ((driver (parse-engine engine))
         (session (open-live-session engine url)))
    (dynamic-wind
     (lambda () #t)
     (lambda ()
       (map (lambda (row) (format #f "~a" (cdr (car row))))
            (fetch-sql-rows (sql-session-db session) sql
                            #:engine driver
                            #:context "live integration test query")))
     (lambda () (sql-close! session)))))

(define (safe-reset-live-database! engine url)
  "Reset the test tables during cleanup, without hiding an earlier failure."
  (catch #t
         (lambda () (reset-live-database! engine url))
         (lambda args #f)))

(define (table-exists-values engine url table)
  "Rows naming TABLE in the current schema, as strings."
  (query-values engine url
                (dialect-history-table-exists-query (parse-engine engine) table)))

(define (contains? haystack needle)
  (and haystack (string-contains haystack needle) #t))

(define (passed? result)
  (and (pair? result)
       (eq? #t (assoc-ref result 'assertion-successful))))

(define (verdict vc results)
  "The result a case ends on, given the RESULTS of its assertions."
  (let ((failed (filter (lambda (result) (not (passed? result))) results)))
    (if (null? failed)
        (car (reverse results))
        ((assert-true #f #:name "an earlier assertion in this case failed") vc))))

(define (release-live-holder! holder driver)
  "Release HOLDER's migration lock and close its connection."
  (let ((db (sql-session-db holder)))
    (for-each
     (lambda (statement)
       (catch #t
              (lambda ()
                (execute-sql! db statement
                              #:context "releasing the live test lock"))
              (lambda args #f)))
     (dialect-unlock-statements driver "migrations_history"))
    (sql-close! holder)))

(define (seconds-between a b)
  (+ (- (car b) (car a))
     (/ (- (cdr b) (cdr a)) 1000000.0)))


;;; ---------------------------------------------------------------------------
;;; Cases
;;; ---------------------------------------------------------------------------

(define (live-hooks-case vc engine url)
  "Lifecycle SQL hooks run in order on a live ENGINE database."
  (verdict
   vc
   (let* ((dir (scratch-directory (format #f "hooks-~a" engine)))
          (migrations (format #f "~a/migrations" dir))
          (hooks (format #f "~a/hooks" migrations)))
     (mkdir migrations)
     (mkdir hooks)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (reset-live-database! engine url)
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE mt_live_hook_items (id INTEGER);\n")
        (write-file! (format #f "~a/before-migrate.sql" hooks)
                     "CREATE TABLE mt_live_hook_log (seq INTEGER, event VARCHAR(64));\n")
        (write-file! (format #f "~a/before-each.sql" hooks)
                     "INSERT INTO mt_live_hook_log (seq, event) VALUES (1, 'before:${tag}');\n")
        (write-file! (format #f "~a/after-each.sql" hooks)
                     "INSERT INTO mt_live_hook_log (seq, event) VALUES (2, 'after');\n")
        (write-file! (format #f "~a/after-migrate.sql" hooks)
                     "INSERT INTO mt_live_hook_log (seq, event) VALUES (3, 'done');\n")
        (let* ((result (run-main-capture
                        (list "migrate" "-m" migrations "-c" url "-d" engine
                              "--placeholder" "tag=live")))
               (events (query-values engine url
                                     "SELECT event FROM mt_live_hook_log ORDER BY seq"))
               (names (query-values engine url
                                    "SELECT name FROM migrations_history ORDER BY id"))
               (items-exists? (table-exists-values engine url "mt_live_hook_items")))
          (list
           ((assert-equal #:expect 0 #:got (assq-ref result 'exit)
                          #:name (format #f "~a migrate with hooks exits 0" engine))
            vc)
           ((assert-true (contains? (assq-ref result 'out)
                                    "MIGRATIONS COMPLETED SUCCESSFULLY")
                         #:name (format #f "~a hooks migrate finishes" engine))
            vc)
           ((assert-equal #:expect '("before:live" "after" "done")
                          #:got events
                          #:name (format #f "~a hooks ran in order with the placeholder" engine))
            vc)
           ((assert-equal #:expect '("2026-01-01_00:00:00_init.sql")
                          #:got names
                          #:name (format #f "~a hooks are not recorded in the ledger" engine))
            vc)
           ((assert-true (pair? items-exists?)
                         #:name (format #f "~a migration created its table" engine))
            vc))))
      (lambda ()
        (safe-reset-live-database! engine url)
        (cleanup-directory! dir))))))

(define (live-baseline-case vc engine url)
  "baseline records state without running SQL on a live ENGINE database."
  (verdict
   vc
   (let* ((dir (scratch-directory (format #f "baseline-~a" engine)))
          (migrations (format #f "~a/migrations" dir)))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (reset-live-database! engine url)
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE mt_live_baseline_one (id INTEGER);\n")
        (write-file! (format #f "~a/2026-02-01_00:00:00_more.sql" migrations)
                     "CREATE TABLE mt_live_baseline_two (id INTEGER);\n")
        (let* ((dry (run-main-capture
                     (list "baseline" "--dry-run" "-m" migrations "-c" url
                           "-d" engine "--target" "2026-01-01")))
               (real (run-main-capture
                      (list "baseline" "-m" migrations "-c" url
                            "-d" engine "--target" "2026-01-01")))
               (names (query-values engine url
                                    "SELECT name FROM migrations_history ORDER BY id"))
               (first-exists?
                (table-exists-values engine url "mt_live_baseline_one"))
               (second-exists?
                (table-exists-values engine url "mt_live_baseline_two")))
          (list
           ((assert-equal #:expect 0 #:got (assq-ref dry 'exit)
                          #:name (format #f "~a baseline --dry-run exits 0" engine))
            vc)
           ((assert-true (contains? (assq-ref dry 'out) "WOULD BASELINE")
                         #:name (format #f "~a baseline --dry-run announces its rows" engine))
            vc)
           ((assert-equal #:expect 0 #:got (assq-ref real 'exit)
                          #:name (format #f "~a baseline exits 0" engine))
            vc)
           ((assert-true (contains? (assq-ref real 'out) "BASELINED 1")
                         #:name (format #f "~a baseline records one migration" engine))
            vc)
           ((assert-true (contains? (assq-ref real 'out) "does not verify")
                         #:name (format #f "~a baseline says it does not verify the schema" engine))
            vc)
           ((assert-equal #:expect '("2026-01-01_00:00:00_init.sql")
                          #:got names
                          #:name (format #f "~a baseline writes only rows at or below the target" engine))
            vc)
           ((assert-equal #:expect '() #:got first-exists?
                          #:name (format #f "~a baseline did not run the first migration" engine))
            vc)
           ((assert-equal #:expect '() #:got second-exists?
                          #:name (format #f "~a baseline did not run the second migration" engine))
            vc))))
      (lambda ()
        (safe-reset-live-database! engine url)
        (cleanup-directory! dir))))))

(define (live-lock-timeout-case vc engine url)
  "--lock-timeout bounds the wait for the migration lock on a live ENGINE database."
  (verdict
   vc
   (let* ((dir (scratch-directory (format #f "lock-~a" engine)))
          (migrations (format #f "~a/migrations" dir))
          (driver (parse-engine engine))
          (holder #f))
     (mkdir migrations)
     (dynamic-wind
      (lambda () #t)
      (lambda ()
        (reset-live-database! engine url)
        (write-file! (format #f "~a/2026-01-01_00:00:00_init.sql" migrations)
                     "CREATE TABLE mt_live_lock_items (id INTEGER);\n")
        (set! holder (open-live-session engine url))
        (let ((db (sql-session-db holder)))
          (for-each
           (lambda (statement)
             (if (mysql-engine? driver)
                 (fetch-sql-rows db statement
                                 #:engine driver
                                 #:context "holding the live test migration lock")
                 (execute-sql! db statement
                               #:context "holding the live test migration lock")))
           (dialect-lock-statements driver "migrations_history"
                                    #:timeout 10)))
        (let* ((started (gettimeofday))
               (result (run-main-capture
                        (list "migrate" "-m" migrations "-c" url "-d" engine
                              "--lock-timeout" "1")))
               (elapsed (seconds-between started (gettimeofday)))
               (lock-items-exists?
                (table-exists-values engine url "mt_live_lock_items"))
               (timeout-results
                (list
                 ((assert-equal #:expect 1 #:got (assq-ref result 'exit)
                                #:name (format #f "~a locked database exits 1" engine))
                  vc)
                 ((assert-true (>= elapsed 0.8)
                               #:name (format #f "~a waited about the requested second" engine))
                  vc)
                 ((assert-true (contains? (assq-ref result 'err)
                                          "could not take the migration lock")
                               #:name (format #f "~a error names the migration lock" engine))
                  vc)
                 ((assert-true (and (contains? (assq-ref result 'err)
                                               "mutastructura:migrations_history")
                                    (contains? (assq-ref result 'err)
                                               "waited 1 second"))
                               #:name (format #f "~a error names the lock and timeout" engine))
                  vc)
                 ((assert-equal #:expect '() #:got lock-items-exists?
                                #:name (format #f "~a timed-out migrate ran no migration" engine))
                  vc))))
          (release-live-holder! holder driver)
          (set! holder #f)
          (let* ((granted (run-main-capture
                           (list "migrate" "-m" migrations "-c" url "-d" engine
                                 "--lock-timeout" "1")))
                 (granted-items?
                  (table-exists-values engine url "mt_live_lock_items"))
                 (granted-names
                  (query-values engine url
                                "SELECT name FROM migrations_history ORDER BY id")))
            (append
             timeout-results
             (list
              ((assert-equal #:expect 0 #:got (assq-ref granted 'exit)
                             #:name (format #f "~a migrate with --lock-timeout exits 0 when the lock is free" engine))
               vc)
              ((assert-true (contains? (assq-ref granted 'out)
                                       "MIGRATIONS COMPLETED SUCCESSFULLY")
                            #:name (format #f "~a free lock lets the migration finish" engine))
               vc)
              ((assert-true (pair? granted-items?)
                            #:name (format #f "~a free lock ran the migration" engine))
               vc)
              ((assert-equal #:expect '("2026-01-01_00:00:00_init.sql")
                             #:got granted-names
                             #:name (format #f "~a free lock recorded the migration" engine))
               vc))))))
      (lambda ()
        (when holder (release-live-holder! holder driver))
        (safe-reset-live-database! engine url)
        (cleanup-directory! dir))))))

(define (postgres-hooks-case vc)
  (live-hooks-case vc "postgresql" postgres-url))

(define (postgres-baseline-case vc)
  (live-baseline-case vc "postgresql" postgres-url))

(define (postgres-lock-timeout-case vc)
  (live-lock-timeout-case vc "postgresql" postgres-url))

(define (mysql-hooks-case vc)
  (live-hooks-case vc "mysql" mysql-url))

(define (mysql-baseline-case vc)
  (live-baseline-case vc "mysql" mysql-url))

(define (mysql-lock-timeout-case vc)
  (live-lock-timeout-case vc "mysql" mysql-url))

(define (spec)
  (veritas-run #:concurrent? #f
               #:shuffle? #f
               (suite "live PostgreSQL integration (MUTASTRUCTURA_TEST_POSTGRES_URL)"
                      #:skip? (not postgres-url)
                      #:concurrent? #f
                      #:shuffle? #f
                      (test "hooks run on live PostgreSQL"
                            #:shuffle? #f
                            postgres-hooks-case)
                      (test "baseline records state on live PostgreSQL"
                            #:shuffle? #f
                            postgres-baseline-case)
                      (test "--lock-timeout bounds the lock wait on live PostgreSQL"
                            #:shuffle? #f
                            postgres-lock-timeout-case))
               (suite "live MySQL integration (MUTASTRUCTURA_TEST_MYSQL_URL)"
                      #:skip? (not mysql-url)
                      #:concurrent? #f
                      #:shuffle? #f
                      (test "hooks run on live MySQL"
                            #:shuffle? #f
                            mysql-hooks-case)
                      (test "baseline records state on live MySQL"
                            #:shuffle? #f
                            mysql-baseline-case)
                      (test "--lock-timeout bounds the lock wait on live MySQL"
                            #:shuffle? #f
                            mysql-lock-timeout-case))))

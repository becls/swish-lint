;;; Copyright 2020 Beckman Coulter, Inc.
;;;
;;; Permission is hereby granted, free of charge, to any person
;;; obtaining a copy of this software and associated documentation
;;; files (the "Software"), to deal in the Software without
;;; restriction, including without limitation the rights to use, copy,
;;; modify, merge, publish, distribute, sublicense, and/or sell copies
;;; of the Software, and to permit persons to whom the Software is
;;; furnished to do so, subject to the following conditions:
;;;
;;; The above copyright notice and this permission notice shall be
;;; included in all copies or substantial portions of the Software.
;;;
;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT
;;; HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY,
;;; WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;; DEALINGS IN THE SOFTWARE.

#!chezscheme
(import
 (checkers)
 (chezscheme)
 (config)
 (config-params)
 (flycheck)
 (indent)
 (json)
 (keywords)
 (lsp)
 (software-info)
 (swish imports)
 (tower)
 (tower-client)
 (trace))

(define tower-port-number
  (cond
   [(getenv "SWISH_LINT_PORT") =>
    (lambda (s)
      (let ([port (string->number s)])
        (unless (and port (fixnum? port) (< 0 port 65536))
          (errorf #f "SWISH_LINT_PORT must be an integer from 1 to 65535"))
        port))]
   [else 51342]))

(define cli
  (cli-specs
   default-help
   [doctor --doctor bool "check your system for potential problems"]
   [lsp --lsp bool "start Language Server Protocol mode"]
   [format --format (string "<format>")
     '("format specifiers that include the following"
       "substitution strings:"
       "%file, %type, %line, %column, %bfp, %efp, %msg")]
   [regexp-pass -r (list "<type>" "<regexp>")
     "report <regexp> matches as <type>={info|warning|error}"]
   [indent --indent bool "indent files (edit in-place)"]
   [check-indent --check-indent bool
     "report files that --indent would change, without changing them"]
   [tower --tower bool "start tower server"]
   [tower-db --tower-db (string "<filename>") "save tower database to <filename>"]
   [update-keywords --update-keywords bool "update keywords"]
   [user-config --user-config bool "load user configuration"]
   [verbose -v count "show debug messages (tower and indent only)"]
   [version --version bool "print version information"]
   [stdio --stdio bool "Visual Studio Code insists on providing this argument"] ; ignored
   [files (list . "file") "check file"]))

;; Returns the first line that differs, 1-based, and how many differ.
(define (changed-lines old new)
  (let lp ([old old] [new new] [line 1] [first #f] [count 0])
    (cond
     [(and (null? old) (null? new)) (values first count)]
     [else
      (let ([same? (and (pair? old) (pair? new) (string=? (car old) (car new)))])
        (lp (if (pair? old) (cdr old) '())
          (if (pair? new) (cdr new) '())
          (+ line 1)
          (if same? first (or first line))
          (if same? count (+ count 1))))])))

(software-info:install)
(let* ([opt (parse-command-line-arguments cli)]
       [files (or (opt 'files) '())])
  (define (regexp-opt->config)
    (let lp ([ls (or (opt 'regexp-pass) '())])
      (match ls
        [() '()]
        [(,type ,regexp . ,rest)
         (cons `(regexp ,type ,regexp) (lp rest))])))
  ;; Trace output, including an external checker's stderr, would
  ;; otherwise mix into the report on stdout.
  (trace-init)
  (cond
   [(opt 'help)
    (display-help (app:name) cli (opt))
    (exit 0)]
   [(opt 'version)
    (display (versions->string))
    (exit 0)]
   [(opt 'doctor)
    ;; The report includes configuration problems, so they aren't
    ;; printed again.
    (config-error (lambda (msg) (void)))
    (config-output-port (console-output-port))
    (trace-output-port (console-output-port))
    (display (versions->string))
    (newline)
    (fprintf (trace-output-port) "Tower URL: http://localhost:~a/\n" tower-port-number)
    (output-env)
    (config:load-user)
    (newline)
    (printf "Current directory: ~a\n" (cd))
    (let ()
      (define (find-repo dir)
        (if (file-exists? (path-combine dir ".git"))
            dir
            (let ([parent (path-parent dir)])
              (if (string=? parent dir)
                  #f
                  (find-repo parent)))))
      (let ([repo (find-repo (cd))])
        (cond
         [repo
          (printf "Nearest repository: ~a\n" repo)
          (newline)
          (config:load-project repo)]
         [else
          (printf "No repository found\n")])))
    (newline)
    (let ([start (erlang:now)])
      (let-values ([(who files) (lsp:find-files (cd))])
        (printf "Project files: ~a found by ~a in ~a ms\n"
          (length files)
          (match who
            [find-files
             (format "the find-files command ~s" (config:find-files))]
            [git "git ls-files"]
            [directory-walk "walking the directories"])
          (- (erlang:now) start))))
    (exit 0)]
   [(opt 'lsp)
    (config-output-port (console-error-port))
    (optional-checkers (make-optional-passes (regexp-opt->config)))
    (lsp:start-server tower-port-number (console-input-port) (console-output-port))]
   [(opt 'tower)
    (let ([verbose (opt 'verbose)]
          [tower-db (opt 'tower-db)])
      (cond
       [(not (tower:running? tower-port-number))
        (tower:start-server verbose tower-db tower-port-number)]
       [verbose
        (match-let* ([#(ok ,pid) (tower-client:start&link tower-port-number void)])
          (unlink pid)
          (tower-client:shutdown-server)
          (kill pid 'shutdown))
        (let lp ([n 1])
          (receive (after 200 'ok))
          (cond
           [(not (tower:running? tower-port-number)) 'ok]
           [(< n 10) (lp (+ n 1))]
           [else (errorf #f "Tower is still running.")]))
        (tower:start-server verbose tower-db tower-port-number)]
       [else
        (errorf #f "Tower is already running.")]))]
   [(opt 'update-keywords)
    (let ([keywords
           (get-keywords
            (lambda (reason)
              (fprintf (console-error-port) "~a\n" (exit-reason->english reason))
              (flush-output-port (console-error-port))))])
      (match-let* ([#(ok ,pid) (tower-client:start&link tower-port-number void)])
        (unlink pid)
        (tower-client:update-keywords keywords)))]
   [(and (opt 'check-indent) (not (null? files)))
    ;; Exits with 1 when any file would change, for scripts and CI.
    (exit
     (fold-left
      (lambda (acc filename)
        (let* ([text (utf8->string (read-file filename))]
               [indented (indent text)])
          (cond
           [(string=? text indented) acc]
           [else
            (let-values ([(first count)
                          (changed-lines (split text #\newline)
                            (split indented #\newline))])
              (printf "~a: line ~a: indentation differs (~a line~:p)\n"
                filename first count))
            1])))
      0
      files))]
   [(and (opt 'indent) (not (null? files)))
    (let ([verbose (opt 'verbose)])
      (for-each
       (lambda (filename)
         (let* ([text (utf8->string (read-file filename))]
                [start (erlang:now)]
                [indented (indent text)]
                [end (erlang:now)])
           (cond
            [(string=? text indented)
             (printf "Unchanged")]
            [else
             (printf "Formatted")
             (let ([mode (get-mode filename)])
               (rename-path filename (string-append filename "~"))
               (let ([op (open-file-to-write filename)])
                 (on-exit (close-port op)
                   (display indented op)))
               (set-file-mode filename mode))])
           (when verbose
             (printf " ~6:D LOC ~4d ms"
               (let ([ip (open-input-string text)])
                 (let lp ([total 0])
                   (let ([x (get-char ip)])
                     (if (eof-object? x)
                         total
                         (lp (if (eq? x #\newline)
                                 (+ total 1)
                                 total))))))
               (- end start)))
           (printf " ~a\n" filename)
           ))
       files))]
   [(null? files)
    (display-help (app:name) cli (opt))
    (exit 0)]
   [else
    (optional-checkers (make-optional-passes (regexp-opt->config)))
    (when (opt 'user-config)
      (config:load-user))
    (report-format
     (compile-format
      (or (opt 'format) "%file: line %line: %msg")))
    (exit
     (fold-left
      (lambda (acc file)
        (max acc (flycheck:process-file file)))
      0
      files))]))

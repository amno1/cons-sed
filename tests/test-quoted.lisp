;;; test-quoted.lisp --- quoted strings in generated lines, against GNU sed
;;; Copyright (C) 2026  Arthur Miller

;;; The pattern finds strings in ", ' or ` quotes.  It is a POSIX ERE form of
;;; this JavaScript pattern, which uses a look-ahead that ERE does not have:
;;;
;;;   (["'`])(?:(?:\\.|(?!\1)[^\\\n\r\u2028\u2029])*?\1
;;;             |(?:\\.|(?!\1)[^\\\n\r\u2028\u2029])*\\\1)
;;;
;;; There are two kinds of data.  Random short lines check what is matched.
;;; Long lines, each at two sizes, check that no line makes the program fail
;;; or take more than linear time.  GNU sed says what the output should be.
;;;
;;;   sbcl --script tests/test-quoted.lisp     from the directory sed/
;;;
;;; BIN names another directory to take lsed from.

(require :asdf)
(require :sb-posix)

(defparameter *lsed*
  (let ((bin (sb-ext:posix-getenv "BIN")))
    (if bin
        (format nil "~a/lsed" bin)
        (namestring
         (make-pathname :name "lsed" :type nil
                        :directory (append (butlast (pathname-directory
                                                     *load-truename*))
                                           (list "bin"))
                        :defaults *load-truename*)))))

(defparameter *stops*
  (format nil "\\r~c~c" (code-char #x2028) (code-char #x2029))
  "The characters that a quoted string cannot go past, as written in a set.")

(defparameter *alphabet*
  (coerce (list #\a #\x #\Space #\" #\' #\` #\\ #\\ #\\ #\Return
                (code-char #xE9) (code-char #x2028) (code-char #x2029))
          'string)
  "The characters of the random lines.  The pattern treats each one in its own
way, and a backslash is there three times to make it more common.")

(defparameter *random-lines* 300000)

(defparameter *long-lines*
  '(("quote never closed"     "\""     "a"    "")
    ("backslash early"        "\"\\\"" "a"    "")
    ("backslash pairs"        "\""     "\\a"  "\"")
    ("escaped quotes"         "\""     "\\\"" "x")
    ("odd backslash at end"   "\""     "\\\\" "\\\"")
    ("only backslashes"       "\""     "\\"   "")
    ("all three quotes open"  "\"'`"   "a"    "")
    ("all three with escapes" "\"'`"   "\\a"  "")
    ("many short strings"     ""       "'a' \"b\\\"\" `c` " ""))
  "Each long line has a name, a start, a part that is repeated and an end.")

(defparameter *small* 1000000
  "The number of characters in the shorter of the two long lines.")

(defparameter *large* (* 4 *small*))

;; Four times the characters should take about four times as long, and a
;; quadratic matcher takes sixteen times as long.
(defparameter *most-growth* 8)

;; Starting the program takes much of a shorter time than this.
(defparameter *shortest-time* 25000000)

(defvar *checks* 0)
(defvar *failed* 0)

(defun check (ok what &rest arguments)
  "Count a check.  If OK is false, print the format string WHAT with ARGUMENTS."
  (incf *checks*)
  (unless ok
    (incf *failed*)
    (format t "FAIL ~?~%" what arguments)))

;;; The files

(defun pattern-script ()
  "The sed command that replaces each quoted string with <quoted>."
  (loop for quote in '(#\" #\' #\`)
        collect (format nil "~c([^~c\\\\~a]|\\\\[^~a])*\\\\?~c"
                        quote quote *stops* *stops* quote)
          into branches
        finally (return (format nil "s/~{~a~^|~}/<quoted>/g~%" branches))))

(defmacro with-output-file ((stream name) &body body)
  `(with-open-file (,stream ,name :direction :output :if-exists :supersede
                                  :external-format :utf-8)
     ,@body))

(defun write-random-lines (name)
  "Write the random lines to the file NAME.  The seed is fixed, so that every
run has the same lines."
  (with-output-file (out name)
    (loop with state = (sb-ext:seed-random-state 1)
          repeat *random-lines*
          do (loop repeat (random 24 state)
                   for at = (random (length *alphabet*) state)
                   do (write-char (char *alphabet* at) out))
             (terpri out))))

(defun write-long-line (name start part end size)
  "Write to the file NAME one line that has START, then PART as many times as
fits in SIZE characters, then END."
  (with-output-file (out name)
    (write-string start out)
    (loop repeat (floor size (length part))
          do (write-string part out))
    (write-line end out)))

;;; The runs

(defun now ()
  "The time in nanoseconds."
  (multiple-value-bind (seconds nanoseconds)
      (sb-unix::clock-gettime sb-unix::clock-monotonic)
    (+ (* seconds 1000000000) nanoseconds)))

(defun run (program input output &optional setting)
  "Run PROGRAM with the script on the file INPUT, writing to the file OUTPUT.
SETTING is nil or an environment variable to set.  Return the exit code, what
was written to standard error and the time taken in nanoseconds."
  (let* ((errors (make-string-output-stream))
         (start (now))
         (process
           (sb-ext:run-program
            "timeout"
            (list "30" "prlimit" "--as=4000000000" program
                  "-E" "-f" "quoted.sed" input)
            :search t :output output :if-output-exists :supersede
            :error errors
            :environment (append (and setting (list setting))
                                 (list "LC_ALL=C.UTF-8")
                                 (sb-ext:posix-environ)))))
    (values (sb-ext:process-exit-code process)
            (get-output-stream-string errors)
            (- (now) start))))

(defun same-file-p (one two)
  (zerop (sb-ext:process-exit-code
          (sb-ext:run-program "cmp" (list "-s" one two) :search t))))

(defun first-difference (input wanted got)
  "Print the first line on which the files WANTED and GOT differ, and the line
of the file INPUT that it came from."
  (with-open-file (in input :external-format :utf-8)
    (with-open-file (want wanted :external-format :utf-8)
      (with-open-file (have got :external-format :utf-8)
        (loop for number from 1
              for line = (read-line in nil)
              for one = (read-line want nil)
              for two = (read-line have nil)
              while line
              unless (equal one two)
                do (format t "  line ~d: ~s~%  wanted ~s~%  got    ~s~%"
                           number line one two)
                   (return))))))

;;; The checks

(defun check-random-lines (setting)
  "Check what lsed does with the random lines.  SETTING is as in RUN."
  (multiple-value-bind (code errors) (run *lsed* "random" "got" setting)
    (let ((same (same-file-p "want" "got")))
      (check (and (eql code 0) (string= errors "") same)
             "random lines ~@[~a~]: exit ~a ~a" setting code errors)
      (unless same
        (first-difference "random" "want" "got")))))

(defun check-long-run (name input wanted setting)
  "Run lsed on the long line in the file INPUT and check that it writes what is
in the file WANTED.  NAME and SETTING say which run it is.  Return the time."
  (multiple-value-bind (code errors time) (run *lsed* input "got" setting)
    (check (and (eql code 0) (string= errors "") (same-file-p wanted "got"))
           "~a, ~a ~@[~a~]: exit ~a ~a" name input setting code errors)
    time))

(defun check-long-line (name start part end)
  "Check the long line made of START, PART and END at both sizes, with and
without native code.  NAME says which line it is."
  (write-long-line "small" start part end *small*)
  (write-long-line "large" start part end *large*)
  (check (and (eql (run "sed" "small" "want-small") 0)
              (eql (run "sed" "large" "want-large") 0))
         "~a: GNU sed failed" name)
  (loop for setting in '(nil "CONS_RE_NO_JIT=1")
        for small = (check-long-run name "small" "want-small" setting)
        for large = (check-long-run name "large" "want-large" setting)
        do (check (<= large (* *most-growth* (max small *shortest-time*)))
                  "~a ~@[~a~]: ~d ms for ~d characters, ~d ms for ~d"
                  name setting (round small 1000000) *small*
                  (round large 1000000) *large*)))

(defun run-checks ()
  (with-output-file (out "quoted.sed")
    (write-string (pattern-script) out))
  (write-random-lines "random")
  (check (eql (run "sed" "random" "want") 0) "random lines: GNU sed failed")
  ;; If nothing is replaced, the data does not test anything.
  (check (not (same-file-p "random" "want"))
         "random lines: no quoted string in them")
  (loop for setting in '(nil "CONS_RE_NO_JIT=1")
        do (check-random-lines setting))
  (loop for (name start part end) in *long-lines*
        do (check-long-line name start part end)))

(defun main ()
  "Run the checks in a new directory, and remove it afterwards."
  (let* ((directory (format nil "~atest-quoted-~d/"
                            (namestring (uiop:temporary-directory))
                            (sb-unix:unix-getpid)))
         ;; Lisp and the programs that are run must agree on where the files
         ;; are.
         (*default-pathname-defaults* (pathname directory)))
    (ensure-directories-exist directory)
    (unwind-protect
         (progn
           (sb-posix:chdir directory)
           (run-checks))
      (sb-posix:chdir "/")
      (uiop:delete-directory-tree (pathname directory) :validate t))
    (format t "~d checks, ~d failed~%" *checks* *failed*)
    (sb-ext:exit :code (if (zerop *failed*) 0 1))))

(main)

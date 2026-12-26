;;; 3x3-node.lisp --- a quoted-string job in Node and in lsed, 3 sets x 3 runs
;;; Copyright (C) 2026  Arthur Miller

;;; The job replaces every quoted string with <quoted>.  Node runs the job's
;;; first JavaScript pattern and the one that replaced it, and lsed runs a
;;; POSIX ERE form of the latter, with one thread and with its own choice.
;;;
;;; As in 3x3-cli.lisp, there are 3 sets of 3 runs, the best of each set is
;;; kept, and the median of the three is reported.  The order of the contenders
;;; rotates, and all of them have to write the same output.  A time includes
;;; the start of the program.
;;;
;;;   sbcl --script tests/bench/3x3-node.lisp [OUTPUT-FILE]
;;;
;;; SED_BIN names lsed, by default bin/lsed.

(require :sb-md5)

(defparameter *sets* 3)
(defparameter *runs* 3)
(defparameter *here* (directory-namestring *load-truename*))
(defparameter *lsed*
  (or (sb-ext:posix-getenv "SED_BIN")
      (namestring (merge-pathnames "../../bin/lsed" *here*))))
(defparameter *data*
  (format nil "/dev/shm/lsed-node-bench-~d/" (sb-unix:unix-getpid)))
(defparameter *size* (* 8 1024 1024)
  "The number of bytes in each of the large files.")
(defparameter *contenders* #("node-first" "node-fixed" "lsed-1t" "lsed"))

;;; The files

(defmacro with-output-file ((stream name) &body body)
  `(with-open-file (,stream ,name :direction :output :if-exists :supersede
                                  :external-format :utf-8)
     ,@body))

(defun data-file (name)
  (concatenate 'string *data* name))

(defun sed-script ()
  "The sed command that replaces each quoted string with <quoted>."
  (loop with stops = (format nil "\\r~c~c" (code-char #x2028)
                             (code-char #x2029))
        for quote in '(#\" #\' #\`)
        collect (format nil "~c([^~c\\\\~a]|\\\\[^~a])*\\\\?~c"
                        quote quote stops stops quote)
          into branches
        finally (return (format nil "s/~{~a~^|~}/<quoted>/g~%" branches))))

(defun message-line (number)
  "An error message with a quoted string in it."
  (case (mod number 4)
    (0 (format nil "open \"a \\\"b\\\" c~d\" failed" number))
    (1 (format nil "cannot read '/var/log/app/~d.log': denied" number))
    (2 (format nil "module `loader-~d` not found" number))
    (t (format nil "cd \"C:\\dir~d\\\" failed" number))))

(defun plain-line (number)
  "A log line with no quoted string."
  (format nil "worker ~d finished request ~d in ~d ms"
          (mod number 16) number (mod number 97)))

(defun long-line (number)
  "A message with a quoted string of about 1000 characters."
  (let ((filler (format nil "~v@{~a~:*~}" 50 "abcdef gh ")))
    (format nil "value ~d \"~a \\\"x\\\" ~a\" rejected" number filler filler)))

(defun write-large-file (name line)
  "Write the file NAME from the lines that the function LINE gives for 0, 1
and so on, until it has *SIZE* bytes."
  (declare (type function line))
  (with-output-file (out (data-file name))
    (loop with written = 0
          for number from 0
          for text = (funcall line number)
          while (< written *size*)
          do (write-line text out)
             (incf written (1+ (length text))))))

(defun write-bad-file (name copies)
  "Write the file NAME with a quote that is never closed, followed by COPIES
of backslash and a."
  (with-output-file (out (data-file name))
    (format out "bad \"~v@{~a~:*~}~%" copies "\\a")))

(defun write-files ()
  "Write all the files.  Return the names of the large ones and of the bad
ones."
  (ensure-directories-exist *data*)
  (with-output-file (out (data-file "quoted.sed"))
    (write-string (sed-script) out))
  (write-large-file "messages" #'message-line)
  (write-large-file "no quotes" #'plain-line)
  (write-large-file "long strings" #'long-line)
  (loop for copies in '(22 24 26)
        for name = (format nil "bad, ~d copies" copies)
        do (write-bad-file name copies)
        collect name into bad
        finally (return (values '("messages" "no quotes" "long strings")
                                bad))))

;;; The runs

(defun now ()
  "The time in nanoseconds."
  (multiple-value-bind (seconds nanoseconds)
      (sb-unix::clock-gettime sb-unix::clock-monotonic)
    (+ (* seconds 1000000000) nanoseconds)))

(defun command (contender file)
  "Return the program, the arguments and the environment variables with which
CONTENDER is run on FILE."
  (let ((node (list (concatenate 'string *here* "3x3-node.js")))
        (sed (list "-E" "-f" (data-file "quoted.sed") (data-file file))))
    (cond ((string= contender "node-first")
           (values "node" (append node (list "first" (data-file file))) '()))
          ((string= contender "node-fixed")
           (values "node" (append node (list "fixed" (data-file file))) '()))
          ((string= contender "lsed-1t")
           (values *lsed* sed '("SED_THREADS=1")))
          (t (values *lsed* sed '())))))

(defun run-once (contender file)
  "Run CONTENDER on FILE.  Return the time in nanoseconds and the MD5 of what
it wrote."
  (multiple-value-bind (program arguments settings) (command contender file)
    (let* ((start (now))
           (process (sb-ext:run-program
                     "timeout" (list* "60" program arguments)
                     :search t :output (data-file "out")
                     :if-output-exists :supersede :error *error-output*
                     :environment (append settings (list "LC_ALL=C.UTF-8")
                                          (sb-ext:posix-environ))))
           (time (- (now) start)))
      (unless (eql (sb-ext:process-exit-code process) 0)
        (error "~a failed on ~a" contender file))
      (values time (sb-md5:md5sum-file (data-file "out"))))))

(defun run-all (files order bests sums)
  "Run the contenders, in the order ORDER, on each of FILES.  Keep the least
time of each in BESTS, and check the output against SUMS."
  (loop for file in files
        do (loop for contender in order
                 for key = (cons contender file)
                 do (multiple-value-bind (time sum) (run-once contender file)
                      (setf (gethash key bests)
                            (min time (gethash key bests time)))
                      (unless (equalp sum (gethash file sums sum))
                        (error "~a writes other output on ~a" contender file))
                      (setf (gethash file sums) sum)))))

(defun measure (files)
  "Return the best times of each set, as a list of tables."
  (loop with sums = (make-hash-table :test 'equal)
        with count = (length *contenders*)
        for set below *sets*
        for bests = (make-hash-table :test 'equal)
        do (loop for run below *runs*
                 for order = (loop for i below count
                                   collect (svref *contenders*
                                                  (mod (+ i set run) count)))
                 do (format *error-output* "  set ~d run ~d~%"
                            (1+ set) (1+ run))
                    (run-all files order bests sums))
        collect bests))

;;; The report

(defun times-of (tables contender file)
  "The set bests of CONTENDER on FILE, the least first."
  (sort (loop for table in tables
              collect (gethash (cons contender file) table))
        #'<))

(defun median-time (tables contender file)
  (let ((times (times-of tables contender file)))
    (nth (floor (length times) 2) times)))

(defun spread (tables file)
  "The largest difference between set bests of one contender on FILE, in
percent of their median."
  (loop for contender across *contenders*
        for times = (times-of tables contender file)
        maximize (/ (* 100 (- (car (last times)) (first times)))
                    (median-time tables contender file))))

(defun report-rows (stream tables files value)
  "Write to STREAM one row for each of FILES.  VALUE turns a file and its
median time into the number to print."
  (declare (type function value))
  (format stream "~18a~{ ~11@a~}  spread%~%" "" (coerce *contenders* 'list))
  (loop for file in files
        do (format stream "~18a~{ ~11,1f~}  ~6,1f~%" file
                   (loop for contender across *contenders*
                         collect (funcall value file
                                          (median-time tables contender file)))
                   (spread tables file))))

(defun cpu-name ()
  (with-open-file (in "/proc/cpuinfo")
    (loop for line = (read-line in nil)
          while line
          when (eql 0 (search "model name" line))
            return (string-trim " " (subseq line (1+ (position #\: line)))))))

(defun print-report (stream tables large bad)
  (format stream "Quoted strings replaced, ~d sets x ~d runs: median of the ~
                  best of each set.~%CPU: ~a.  A time includes the start of ~
                  the program.~%~%" *sets* *runs* (cpu-name))
  (format stream "MB/s (10^6 bytes), higher is better~%")
  (report-rows stream tables large
               (lambda (file time)
                 (with-open-file (in (data-file file)
                                     :element-type '(unsigned-byte 8))
                   (/ (* 1000.0 (file-length in)) time))))
  (format stream "~%Milliseconds for one line with a quote that is never ~
                  closed, lower is better~%")
  (report-rows stream tables bad
               (lambda (file time)
                 (declare (ignore file))
                 (/ time 1000000.0))))

(defun main (out-file)
  (unwind-protect
       (multiple-value-bind (large bad) (write-files)
         (let* ((tables (measure (append large bad)))
                (text (with-output-to-string (s)
                        (print-report s tables large bad))))
           (write-string text)
           (when out-file
             (with-output-file (out out-file)
               (write-string text out)))))
    (sb-ext:delete-directory *data* :recursive t)))

(main (second sb-ext:*posix-argv*))

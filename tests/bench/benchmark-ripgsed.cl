;;; benchmark-ripgsed.cl -- REPL benchmark: in-process cons-sed vs ripgsed.
;;;
;;; Commentary:
;;;
;;; Uses trivial-benchmark to time in-process cons-sed (zero startup overhead)
;;; alongside ripgsed invoked as a subprocess (~1-2 ms Rust CLI startup).
;;; Because ripgsed is not a Lisp library, use 3x3-ripgsed.lisp for
;;; apples-to-apples cold CLI comparisons.
;;;
;;; Usage from REPL:
;;;   (asdf:load-system "cons-sed")
;;;   (asdf:load-system "trivial-benchmark")
;;;   (load "tests/bench/benchmark-ripgsed.cl")
;;;   (sed-ripgsed-benchmark:ripgsed-suite :iterations 10)
;;;   (sed-ripgsed-benchmark:ripgsed-suite :only "range" :report t)

(defpackage #:sed-ripgsed-benchmark
  (:use #:cl)
  (:export #:*data-dir*
           #:*ripgsed-bin*
           #:*cases*
           #:ripgsed-suite))

(in-package #:sed-ripgsed-benchmark)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (org.shirakumo.trivial-benchmark:add-nickname))

(defvar *here*
  (let ((file (or *load-truename* *compile-file-truename*)))
    (if file
        (make-pathname :name nil :type nil :defaults file)
        *default-pathname-defaults*)))

(defvar *data-dir* (merge-pathnames "data/" *here*))
(defvar *ripgsed-bin*
  (or (sb-ext:posix-getenv "RIPGSED_BIN")
      (namestring (merge-pathnames "repos/sed/ripgsed/target/release/ripgsed"
                                   (user-homedir-pathname)))))

;; (label file script &key regexp-extended quiet utf8)
(defparameter *cases*
  '(("s/a/X/g          16M sparse" "lines-16m-sparse.txt" "s/a/X/g")
    ("s/a/X/g          16M dense"  "lines-16m-dense.txt"  "s/a/X/g")
    ("s/a/X/gI         16M dense"  "lines-16m-dense.txt"  "s/a/X/gI")
    ("s/foobar/QUX/g   16M sparse" "lines-16m-sparse.txt" "s/foobar/QUX/g")
    ("s/foobar/QUX/g   16M dense"  "lines-16m-dense.txt"  "s/foobar/QUX/g")
    ("-E s/alt/HIT/g   16M sparse" "lines-16m-sparse.txt" "s/foo|bar|baz/HIT/g" :regexp-extended t)
    ("-E s/[a-z]+/Z/g  16M dense"  "lines-16m-dense.txt"  "s/[a-z]+/Z/g"        :regexp-extended t)
    ("-E s/[a-zA-Z]+/Z 16M dense"  "lines-16m-dense.txt"  "s/[a-zA-Z]+/Z/g"     :regexp-extended t)
    ("-E s/[^f]+/Z/g   16M dense"  "lines-16m-dense.txt"  "s/[^f]+/Z/g"         :regexp-extended t)
    ("-E s/\\s+/ /g     16M dense" "lines-16m-dense.txt"  "s/\\s+/ /g"          :regexp-extended t :utf8 t)
    ("-E s/\\w+/W/g     16M dense" "lines-16m-dense.txt"  "s/\\w+/W/g"          :regexp-extended t :utf8 t)
    ("-E s/foobar$/E   16M sparse" "lines-16m-sparse.txt" "s/foobar$/E/"        :regexp-extended t)
    ("-E s/.*/\\U&/    16M dense"  "lines-16m-dense.txt"  "s/.*/\\U&/"          :regexp-extended t)
    ("y/a-z/A-Z/       16M dense"  "lines-16m-dense.txt"  "y/abcdefghijklmnopqrstuvwxyz/ABCDEFGHIJKLMNOPQRSTUVWXYZ/")
    ("-n /foobar/p     16M sparse" "lines-16m-sparse.txt" "/foobar/p"           :quiet t)
    ("-n 1~2p          16M sparse" "lines-16m-sparse.txt" "1~2p"                :quiet t)))

(defun %file-byte-size (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (file-length s)))

(defun %median (numbers)
  (let* ((sorted (sort (copy-list numbers) #'<))
         (n (length sorted))
         (mid (floor n 2)))
    (if (oddp n)
        (nth mid sorted)
        (* 0.5d0 (+ (nth (1- mid) sorted) (nth mid sorted))))))

(defun %geomean (ratios)
  (exp (/ (reduce #'+ (mapcar (lambda (x) (log (max 1d-9 (float x 1d0)))) ratios))
          (max 1 (length ratios)))))

(defun %clean-env (single-thread)
  (let ((base (remove-if (lambda (e)
                           (or (eql 0 (search "RIPGSED_JOBS=" e))
                               (eql 0 (search "LC_ALL=" e))
                               (eql 0 (search "LANG=" e))))
                         (sb-ext:posix-environ))))
    (append (list "LC_ALL=C" "LANG=C")
            (when single-thread (list "RIPGSED_JOBS=1"))
            base)))

(defun %run-cons (program path devnull-fd threads)
  (let ((in-fd (sb-posix:open path sb-posix:o-rdonly)))
    (unwind-protect
         (multiple-value-bind (rc kind err)
             (if threads
                 (sed.api:process-fd-mmap-or-read program in-fd devnull-fd
                                                  :threads threads)
                 (sed.api:process-fd-mmap-or-read program in-fd devnull-fd))
           (declare (ignore kind))
           (unless (zerop rc)
             (error "process-fd-mmap-or-read failed on ~a: rc=~d errno=~a"
                    path rc err)))
      (sb-posix:close in-fd))))

(defun %run-ripgsed (path script regexp-extended quiet single-thread)
  (let* ((args (append (when quiet '("-n"))
                       (when regexp-extended '("-E"))
                       (list script path)))
         (proc (sb-ext:run-program *ripgsed-bin* args
                                   :search nil
                                   :environment (%clean-env single-thread)
                                   :output "/dev/null"
                                   :if-output-exists :supersede
                                   :error *error-output*)))
    (unless (zerop (sb-ext:process-exit-code proc))
      (error "ripgsed failed on ~a with exit code ~d"
             script (sb-ext:process-exit-code proc)))))

(defun %sample (fn &key (iterations 10) (warmup 2))
  (let ((timer (make-instance 'tb:timer))
        (times '())
        (inv-tps (/ 1d0 (float internal-time-units-per-second 1d0))))
    (loop repeat warmup do (funcall fn))
    (loop repeat iterations do
      (tb:with-sampling (timer)
        (let ((t0 (get-internal-real-time)))
          (funcall fn)
          (push (* (max 1 (- (get-internal-real-time) t0)) inv-tps) times))))
    (values timer (%median times) (reduce #'min times))))

(defun %ripgsed-version ()
  (let ((out (with-output-to-string (s)
               (ignore-errors
                (sb-ext:run-program *ripgsed-bin* '("--version")
                                    :search nil :output s)))))
    (or (with-input-from-string (in out) (read-line in nil)) *ripgsed-bin*)))

(defun ripgsed-suite (&key (iterations 10) (warmup 2) (only "")
                           (tier (cons-re:detect-simd-tier))
                           (report nil) (data-dir *data-dir*)
                           out-file)
  "Benchmark in-process cons-sed (1t & auto) against ripgsed subprocess (1t & auto).
Prints results to stdout and optionally writes them to OUT-FILE."
  (declare (optimize (speed 1) (safety 1) (debug 2)))
  (let ((devnull (sb-posix:open "/dev/null" sb-posix:o-wronly))
        (rows '())
        (cons-re:*simd-tier* tier))
    (unwind-protect
         (loop for (name file script . keys) in *cases*
               when (search only name)
                 do (let* ((path (namestring (truename (merge-pathnames file data-dir))))
                           (bytes (%file-byte-size path))
                           (ere (getf keys :regexp-extended))
                           (quiet (getf keys :quiet))
                           (utf8 (getf keys :utf8))
                           (program (sed.api:compile-script script
                                                            :regexp-extended ere
                                                            :quiet quiet
                                                            :utf8 utf8)))
                      (multiple-value-bind (t-r1 m-r1)
                          (%sample (lambda () (%run-ripgsed path script ere quiet t))
                                   :iterations iterations :warmup warmup)
                        (multiple-value-bind (t-r m-r)
                            (%sample (lambda () (%run-ripgsed path script ere quiet nil))
                                     :iterations iterations :warmup warmup)
                          (multiple-value-bind (t-c1 m-c1)
                              (%sample (lambda () (%run-cons program path devnull 1))
                                       :iterations iterations :warmup warmup)
                            (multiple-value-bind (t-c m-c)
                                (%sample (lambda () (%run-cons program path devnull nil))
                                         :iterations iterations :warmup warmup)
                              (when report
                                (format t "~%--- ~a (cons-1t) ---~%" name) (tb:report t-c1)
                                (format t "~%--- ~a (cons-mt) ---~%" name) (tb:report t-c)
                                (format t "~%--- ~a (rgs-1t) ---~%" name) (tb:report t-r1)
                                (format t "~%--- ~a (rgs-mt) ---~%" name) (tb:report t-r))
                              (push (list name
                                          (/ bytes 1d6 m-r1)
                                          (/ bytes 1d6 m-r)
                                          (/ bytes 1d6 m-c1)
                                          (/ bytes 1d6 m-c))
                                    rows)))))))
      (sb-posix:close devnull))
    (setf rows (nreverse rows))
    (let ((text
            (with-output-to-string (s)
              (format s "sed REPL benchmark: in-process cons-sed (~a) vs ripgsed subprocess (~a)~%"
                      tier (%ripgsed-version))
              (format s "(trivial-benchmark, ~d iters, ~d warmup; MB/s = 10^6 B/s; LC_ALL=C; warm OS cache)~%"
                      iterations warmup)
              (format s "NOTE: cons-sed runs in-process (zero startup); ripgsed runs as a subprocess.~%")
              (format s "      For apples-to-apples cold CLI comparison, use tests/bench/3x3-ripgsed.lisp.~%~%")
              (format s "~28a ~9a ~9a ~9a ~9a ~9a ~9a~%"
                      "case" "rgs-1t" "rgs" "cons-1t" "cons" "1t/rgs1t" "cons/rgs")
              (let ((r-1t '()) (r-mt '()))
                (dolist (row rows)
                  (destructuring-bind (name r1 rg c1 co) row
                    (push (/ c1 (max 1d-9 r1)) r-1t)
                    (push (/ co (max 1d-9 rg)) r-mt)
                    (format s "~28a ~9,1f ~9,1f ~9,1f ~9,1f ~8,2fx ~8,2fx~%"
                            name r1 rg c1 co
                            (/ c1 (max 1d-9 r1))
                            (/ co (max 1d-9 rg)))))
                (when rows
                  (format s "~%~28a ~9a ~9a ~9a ~9a ~8,2fx ~8,2fx~%"
                          (format nil "geomean (~d cases)" (length rows))
                          "" "" "" ""
                          (%geomean r-1t) (%geomean r-mt)))))))
      (write-string text)
      (when out-file
        (with-open-file (s out-file :direction :output :if-exists :supersede)
          (write-string text s))))
    (values)))

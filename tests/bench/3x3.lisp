;;;; tests/bench/3x3.lisp -- 3x3 in-process benchmark comparing scalar,
;;;; single-thread SIMD, and multi-thread parallel SIMD on :cons-sed/api.
;;;;
;;;; Same protocol as basenc/tests/bench/3x3.lisp:
;;;;   - 3 sets x 3 runs; best MB/s per set; median of 3 set bests reported.
;;;;   - Rotates contender order by (mod (+ set run) 3) per run.
;;;;   - Verifies exact output checksum agreement across all contenders.
;;;;
;;;; Environment:
;;;;   LISP     path to SBCL (default: ~/repos/sbcl-512/run-sbcl.sh)
;;;;   ROUNDS   timed iterations per worker case (default: 5)
;;;;   ONLY     optional case substring filter
;;;;   CPU      optional core pin for taskset -c $CPU
;;;;
;;;; Usage:
;;;;   sbcl --script sed/tests/bench/3x3.lisp [OUTPUT-FILE]

(defparameter *sets* 3)
(defparameter *runs* 3)
(defparameter *here* (directory-namestring *load-truename*))
(defparameter *lisp*
  (or (sb-ext:posix-getenv "LISP")
      (namestring
       (merge-pathnames "repos/sbcl-512/run-sbcl.sh" (user-homedir-pathname)))))
(defparameter *new-dir*
  (or (sb-ext:posix-getenv "NEW_DIR")
      (namestring (truename (merge-pathnames "../../" *here*)))))

(defparameter *impls*
  '((:scalar  "scalar")
    (:simd-1t "simd-1t")
    (:simd    "simd")))

(defun split-tabs (line)
  (loop with start = 0
        for pos = (position #\Tab line :start start)
        collect (subseq line start pos)
        while pos do (setf start (1+ pos))))

(defun clean-env (overrides)
  (let* ((prefixes (mapcar (lambda (kv)
                             (concatenate 'string (car kv) "="))
                           overrides))
         (kept (remove-if (lambda (entry)
                            (some (lambda (pfx) (eql 0 (search pfx entry))) prefixes))
                          (sb-ext:posix-environ))))
    (append (mapcar (lambda (kv) (format nil "~a=~a" (car kv) (cdr kv))) overrides)
            kept)))

(defun run-worker (impl dir)
  (let* ((cpu (sb-ext:posix-getenv "CPU"))
         (program (if cpu "taskset" *lisp*))
         (args (append (when cpu (list "-c" cpu *lisp*))
                       (list "--noinform" "--non-interactive" "--no-userinit"
                             "--load" (concatenate 'string *here* "3x3-worker.lisp"))))
         (overrides (append (list (cons "IMPL" (format nil "~(~a~)" impl))
                                  (cons "DIR" (or dir "")))
                            (when (eq impl :scalar)
                              (list (cons "CONS_RE_NO_SIMD" "1")))))
         (env (if (eq impl :scalar)
                  (clean-env overrides)
                  (clean-env (cons (cons "CONS_RE_NO_SIMD" "") overrides))))
         (errors (make-string-output-stream))
         (output (with-output-to-string (out)
                   (sb-ext:run-program program args :output out :error errors
                                                    :search t :environment env)))
         (table (make-hash-table :test 'equal))
         (names '()))
    (with-input-from-string (in output)
      (loop for line = (read-line in nil) while line
            do (let ((parts (split-tabs line)))
                 (when (= (length parts) 3)
                   (push (first parts) names)
                   (setf (gethash (first parts) table)
                         (list (let ((*read-default-float-format* 'double-float))
                                 (read-from-string (second parts)))
                               (third parts)))))))
    (when (zerop (hash-table-count table))
      (error "worker ~a (~a) printed no results; stderr:~%~a"
             impl (or dir "scalar") (get-output-stream-string errors)))
    (values table (nreverse names))))

(defun median (numbers)
  (nth (floor (length numbers) 2) (sort (copy-list numbers) #'<)))

(defun check-sums (table sums)
  (maphash (lambda (name result)
             (let ((old (gethash name sums)))
               (when (and old (string/= old (second result)))
                 (error "output of ~a differs between implementations (~a vs ~a)"
                        name (second result) old))
               (setf (gethash name sums) (second result))))
           table))

(defun run-set (set sums)
  (let ((runs (mapcar (lambda (i) (cons (first i) '())) *impls*))
        (names '())
        (n (length *impls*)))
    (dotimes (r *runs*)
      (format *error-output* "  set ~D/~D run ~D/~D~%"
              (1+ set) *sets* (1+ r) *runs*)
      (let ((k (mod (+ set r) n)))
        (dolist (impl (append (nthcdr k *impls*) (subseq *impls* 0 k)))
          (multiple-value-bind (table order) (run-worker (first impl) *new-dir*)
            (setf names order)
            (push table (cdr (assoc (first impl) runs)))
            (check-sums table sums)))))
    (values runs names)))

(defun best-of (tables names)
  (let ((best (make-hash-table :test 'equal)))
    (dolist (name names best)
      (setf (gethash name best)
            (reduce #'max (mapcar (lambda (table) (first (gethash name table)))
                                  tables))))))

(defun measure ()
  (let ((set-bests (mapcar (lambda (i) (cons (first i) '())) *impls*))
        (sums (make-hash-table :test 'equal))
        (names '()))
    (dotimes (set *sets*)
      (multiple-value-bind (runs order) (run-set set sums)
        (setf names order)
        (dolist (impl *impls*)
          (push (best-of (cdr (assoc (first impl) runs)) names)
                (cdr (assoc (first impl) set-bests))))))
    (values set-bests names)))

(defun median-and-spread (set-bests impl name)
  (let ((vals (mapcar (lambda (m) (gethash name m))
                      (cdr (assoc impl set-bests)))))
    (values (median vals)
            (* 100 (/ (- (reduce #'max vals) (reduce #'min vals))
                      (max 1d-9 (median vals)))))))

(defun case-line (set-bests name)
  (multiple-value-bind (sc sc-sp) (median-and-spread set-bests :scalar name)
    (multiple-value-bind (s1 s1-sp) (median-and-spread set-bests :simd-1t name)
      (multiple-value-bind (sm sm-sp) (median-and-spread set-bests :simd name)
        (format nil "~30a ~9,1f ~9,1f ~9,1f ~8,2fx ~8,2fx ~7,1f"
                name sc s1 sm
                (/ s1 (max 1d-9 sc)) (/ sm (max 1d-9 sc))
                (max sc-sp s1-sp sm-sp))))))

(defun report-lines (set-bests names)
  (list*
   "sed :cons-sed/api in-process benchmark, 3 sets x 3 runs: median of per-set best (MB/s)"
   (format nil "dir:  ~a" *new-dir*)
   (format nil "lisp: ~a" *lisp*)
   ""
   (format nil "~30a ~9a ~9a ~9a ~9a ~9a ~7a"
           "case" "scalar" "simd-1t" "simd-nt" "1t/scal" "nt/scal" "spread%")
   (append
    (mapcar (lambda (name) (case-line set-bests name)) names)
    (list
     ""
     "1t/scal = simd-1t / scalar; nt/scal = simd-nt / scalar (above 1: faster)."
     "spread% = largest difference between 3 set bests relative to median."))))

(defun main (out-file)
  (multiple-value-bind (set-bests names) (measure)
    (let ((text (format nil "~{~a~%~}" (report-lines set-bests names))))
      (write-string text)
      (when out-file
        (with-open-file (s out-file :direction :output
                                    :if-exists :supersede)
          (write-string text s))))))

(let ((args (cdr sb-ext:*posix-argv*)))
  (main (first args)))

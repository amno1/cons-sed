;;;; cons-sed/tests/bench/3x3-ripgsed.lisp -- 3x3 CLI benchmark: cons-sed vs ripgsed.
;;;;
;;;; Protocol:
;;;;   - 3 sets x 3 runs; keep best MB/s per set; report median of 3 set bests.
;;;;   - Rotate contender order by (mod (+ set run) N) per run.
;;;;   - Verify exact md5sum stdout parity across all contenders.
;;;;
;;;; Environment:
;;;;   SED_BIN      path to bin/lsed (default: ../../bin/lsed)
;;;;   GNU_SED      path to GNU sed (default: /usr/bin/sed)
;;;;   RIPGSED_BIN  path to ripgsed (default: ~/repos/sed/ripgsed/target/release/ripgsed)
;;;;   LC_ALL       locale (default: C)
;;;;   ROUNDS       timed invocations per worker pass (default: 3)
;;;;   ONLY         optional substring filter on case names
;;;;   CPU          optional core pin for taskset -c $CPU
;;;;
;;;; Usage:
;;;;   sbcl --script tests/bench/3x3-ripgsed.lisp [OUTPUT-FILE]

(defparameter *sets* 3)
(defparameter *runs* 3)
(defparameter *here* (directory-namestring *load-truename*))
(defparameter *lisp*
  (or (sb-ext:posix-getenv "LISP")
      (namestring
       (merge-pathnames "repos/sbcl-512/run-sbcl.sh" (user-homedir-pathname)))))
(defparameter *sed-bin*
  (or (sb-ext:posix-getenv "SED_BIN")
      (namestring (truename (merge-pathnames "../../bin/lsed" *here*)))))
(defparameter *gnu-sed* (or (sb-ext:posix-getenv "GNU_SED") "/usr/bin/sed"))
(defparameter *ripgsed-bin*
  (or (sb-ext:posix-getenv "RIPGSED_BIN")
      (namestring (merge-pathnames "repos/sed/ripgsed/target/release/ripgsed"
                                   (user-homedir-pathname)))))
(defparameter *locale* (or (sb-ext:posix-getenv "LC_ALL") "C"))

(defparameter *impls*
  '((:gnu     "gnu")
    (:rgs-1t  "rgs-1t")
    (:rgs     "rgs")
    (:cons-1t "cons-1t")
    (:cons    "cons")))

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

(defun run-worker (impl)
  (let* ((cpu (sb-ext:posix-getenv "CPU"))
         (program (if cpu "taskset" *lisp*))
         (args (append (when cpu (list "-c" cpu *lisp*))
                       (list "--noinform" "--non-interactive" "--no-userinit"
                             "--load" (concatenate 'string *here* "3x3-ripgsed-worker.lisp"))))
         (overrides (list (cons "IMPL" (format nil "~(~a~)" impl))
                          (cons "SED_BIN" *sed-bin*)
                          (cons "GNU_SED" *gnu-sed*)
                          (cons "RIPGSED_BIN" *ripgsed-bin*)
                          (cons "LC_ALL" *locale*)
                          (cons "ROUNDS" (or (sb-ext:posix-getenv "ROUNDS") "3"))))
         (env (clean-env overrides))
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
      (error "worker ~a printed no results; stderr:~%~a"
             impl (get-output-stream-string errors)))
    (values table (nreverse names))))

(defun median (numbers)
  (nth (floor (length numbers) 2) (sort (copy-list numbers) #'<)))

(defun geomean (ratios)
  (exp (/ (reduce #'+ (mapcar (lambda (x) (log (max 1d-9 (float x 1d0)))) ratios))
          (max 1 (length ratios)))))

(defun check-sums (table sums impl-label)
  (maphash (lambda (name result)
             (let ((old (gethash name sums)))
               (when (and old (string/= old (second result)))
                 (error "output of ~a differs for ~a (~a vs ~a)"
                        name impl-label (second result) old))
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
          (multiple-value-bind (table order) (run-worker (first impl))
            (setf names order)
            (push table (cdr (assoc (first impl) runs)))
            (check-sums table sums (second impl))))))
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
  (multiple-value-bind (gnu gnu-sp) (median-and-spread set-bests :gnu name)
    (multiple-value-bind (r1 r1-sp) (median-and-spread set-bests :rgs-1t name)
      (multiple-value-bind (rg rg-sp) (median-and-spread set-bests :rgs name)
        (multiple-value-bind (c1 c1-sp) (median-and-spread set-bests :cons-1t name)
          (multiple-value-bind (co co-sp) (median-and-spread set-bests :cons name)
            (format nil "~30a ~8,1f ~8,1f ~8,1f ~8,1f ~8,1f ~7,2fx ~7,2fx ~7,2fx ~6,1f"
                    name gnu r1 rg c1 co
                    (/ co (max 1d-9 rg))
                    (/ c1 (max 1d-9 r1))
                    (/ co (max 1d-9 gnu))
                    (max gnu-sp r1-sp rg-sp c1-sp co-sp))))))))

(defun geomean-line (label set-bests names)
  (let ((r-rgs '()) (r-1t '()) (r-gnu '()))
    (dolist (name names)
      (let ((gnu (median-and-spread set-bests :gnu name))
            (r1  (median-and-spread set-bests :rgs-1t name))
            (rg  (median-and-spread set-bests :rgs name))
            (c1  (median-and-spread set-bests :cons-1t name))
            (co  (median-and-spread set-bests :cons name)))
        (push (/ co (max 1d-9 rg)) r-rgs)
        (push (/ c1 (max 1d-9 r1)) r-1t)
        (push (/ co (max 1d-9 gnu)) r-gnu)))
    (format nil "~30a ~8a ~8a ~8a ~8a ~8a ~7,2fx ~7,2fx ~7,2fx"
            label "" "" "" "" ""
            (geomean r-rgs) (geomean r-1t) (geomean r-gnu))))

(defun version-line (bin)
  (let ((out (with-output-to-string (s)
               (ignore-errors
                (sb-ext:run-program bin '("--version")
                                    :search nil :output s)))))
    (or (with-input-from-string (in out) (read-line in nil))
        bin)))

(defun machine-cpu-line ()
  (or (ignore-errors
       (with-open-file (s "/proc/cpuinfo")
         (loop for line = (read-line s nil) while line
               when (eql 0 (search "model name" line))
                 return (string-trim '(#\Space #\Tab)
                                     (subseq line (1+ (position #\: line)))))))
      "unknown CPU"))

(defun cpu-governor-line ()
  (or (ignore-errors
       (with-open-file (s "/sys/devices/system/cpu/cpu0/cpufreq/scaling_governor")
         (string-trim '(#\Space #\Tab #\Newline) (read-line s nil ""))))
      "unknown"))

(defun report-lines (set-bests names)
  (list*
   "sed vs ripgsed CLI, 3 sets x 3 runs: median of per-set best (MB/s = 10^6 bytes/s)"
   (format nil "gnu:     ~a (~a)" *gnu-sed* (version-line *gnu-sed*))
   (format nil "rgs-1t:  ~a (RIPGSED_JOBS=1, ~a)" *ripgsed-bin* (version-line *ripgsed-bin*))
   (format nil "rgs:     ~a (~a)" *ripgsed-bin* (version-line *ripgsed-bin*))
   (format nil "cons-1t: ~a (SED_THREADS=1)" *sed-bin*)
   (format nil "cons:    ~a" *sed-bin*)
   (format nil "locale:  LC_ALL=~a" *locale*)
   ""
   (format nil "~30a ~8a ~8a ~8a ~8a ~8a ~8a ~8a ~8a ~7a"
           "case" "gnu" "rgs-1t" "rgs" "cons-1t" "cons"
           "cons/rgs" "1t/rgs1t" "cons/gnu" "spread%")
   (append
    (mapcar (lambda (name) (case-line set-bests name)) names)
    (list "")
    (when names
      (list (geomean-line (format nil "geomean (all ~d)" (length names))
                          set-bests names)))
    (list
     ""
     "cons/rgs = cons / rgs; 1t/rgs1t = cons-1t / rgs-1t; cons/gnu = cons / gnu."
     "spread%  = largest difference between 3 set bests relative to median."
     ""
     "----------------------------------------------------------------------------------------------------"
     "BENCHMARK LIMITS (read before citing any ratio):"
     (format nil "  * CPU: ~a (governor: ~a, pin: ~a)"
             (machine-cpu-line) (cpu-governor-line)
             (or (sb-ext:posix-getenv "CPU") "none"))
     (format nil "  * Rounds/pass: ~a" (or (sb-ext:posix-getenv "ROUNDS") "3"))
     "  * Measurement: full cold CLI subprocess wall time (includes SBCL image startup"
     "    vs ~0.4-1.5 ms for GNU sed / ripgsed, which compresses cons-sed ratios)."
     "  * Cache: warm OS page cache, output redirected to /dev/null; md5sum verified."
     "----------------------------------------------------------------------------------------------------"))))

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

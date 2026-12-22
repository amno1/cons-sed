;;;; cons-sed/tests/bench/3x3-ripgsed-worker.lisp -- worker pass for 3x3-ripgsed.lisp.
;;;;
;;;; Runs every benchmark case with one contender binary and prints:
;;;;   case<TAB>MB/s<TAB>md5
;;;;
;;;; Environment:
;;;;   IMPL         gnu | rgs-1t | rgs | cons-1t | cons
;;;;   SED_BIN      path to bin/lsed
;;;;   GNU_SED      path to GNU sed (default: /usr/bin/sed)
;;;;   RIPGSED_BIN  path to ripgsed (default: ~/repos/sed/ripgsed/target/release/ripgsed)
;;;;   LC_ALL       locale (default: C)
;;;;   ROUNDS       timed invocations per case per worker pass (default: 3)
;;;;   ONLY         optional substring filter on case names

(require :sb-posix)

(defvar *here* (directory-namestring *load-truename*))
(defvar *data-dir* (merge-pathnames "data/" *here*))
(defvar *impl* (or (sb-ext:posix-getenv "IMPL") "cons"))
(defvar *sed-bin*
  (or (sb-ext:posix-getenv "SED_BIN")
      (namestring (truename (merge-pathnames "../../bin/lsed" *here*)))))
(defvar *gnu-sed* (or (sb-ext:posix-getenv "GNU_SED") "/usr/bin/sed"))
(defvar *ripgsed-bin*
  (or (sb-ext:posix-getenv "RIPGSED_BIN")
      (namestring (merge-pathnames "repos/sed/ripgsed/target/release/ripgsed"
                                   (user-homedir-pathname)))))
(defvar *locale* (or (sb-ext:posix-getenv "LC_ALL") "C"))
(defvar *rounds* (parse-integer (or (sb-ext:posix-getenv "ROUNDS") "3")))

;; (case-label flags-list data-file input-bytes)
(defparameter *cases*
  '(("s/a/X/g          128M sparse" ("s/a/X/g")                "lines-128m-sparse.txt" 134217728)
    ("s/foobar/QUX/g   128M sparse" ("s/foobar/QUX/g")           "lines-128m-sparse.txt" 134217728)
    ("s/foobar/QUX/g   128M dense"  ("s/foobar/QUX/g")           "lines-128m-dense.txt"  134217728)
    ("-E s/alt/HIT/g   128M sparse" ("-E" "s/foo|bar|baz/HIT/g") "lines-128m-sparse.txt" 134217728)
    ("-E s/[a-z]+/Z/g  128M dense"  ("-E" "s/[a-z]+/Z/g")        "lines-128m-dense.txt"  134217728)
    ("-E s/\\s+/ /g     128M dense" ("-E" "s/\\s+/ /g")          "lines-128m-dense.txt"  134217728)
    ("-E s/\\w+/W/g     128M dense" ("-E" "s/\\w+/W/g")          "lines-128m-dense.txt"  134217728)
    ("-E s/foobar$/E   128M sparse" ("-E" "s/foobar$/E/")        "lines-128m-sparse.txt" 134217728)
    ("-E s/.*/\\U&/    128M dense"  ("-E" "s/.*/\\U&/")          "lines-128m-dense.txt"  134217728)
    ("-n /foobar/p     128M sparse" ("-n" "/foobar/p")           "lines-128m-sparse.txt" 134217728)
    ("y/a-z/A-Z/       128M dense"  ("y/abcdefghijklmnopqrstuvwxyz/ABCDEFGHIJKLMNOPQRSTUVWXYZ/")
                                                                  "lines-128m-dense.txt"  134217728)
    ("-n 1,1000p       128M sparse" ("-n" "1,1000p")             "lines-128m-sparse.txt" 134217728)))

(defun now ()
  (multiple-value-bind (sec usec) (sb-ext:get-time-of-day)
    (+ sec (/ usec 1d6))))

(defun impl-binary-and-env ()
  (let* ((base (remove-if (lambda (entry)
                            (or (eql 0 (search "CONS_RE_NO_SIMD=" entry))
                                (eql 0 (search "CONS_RE_SIMD=" entry))
                                (eql 0 (search "SED_THREADS=" entry))
                                (eql 0 (search "RIPGSED_JOBS=" entry))))
                          (sb-ext:posix-environ)))
         (env (let* ((overrides (list (cons "LC_ALL" *locale*)
                                      (cons "LANG" *locale*)))
                     (prefixes (mapcar (lambda (kv) (concatenate 'string (car kv) "="))
                                       overrides))
                     (kept (remove-if (lambda (entry)
                                        (some (lambda (pfx) (eql 0 (search pfx entry)))
                                              prefixes))
                                      base)))
                (append (mapcar (lambda (kv) (format nil "~a=~a" (car kv) (cdr kv)))
                                overrides)
                        kept))))
    (cond
      ((string= *impl* "gnu")     (values *gnu-sed* env))
      ((string= *impl* "rgs-1t")  (values *ripgsed-bin* (cons "RIPGSED_JOBS=1" env)))
      ((string= *impl* "rgs")     (values *ripgsed-bin* env))
      ((string= *impl* "cons-1t") (values *sed-bin* (cons "SED_THREADS=1" env)))
      ((string= *impl* "cons")    (values *sed-bin* env))
      (t (error "Unknown IMPL: ~a" *impl*)))))

(defun run-once (bin args env output)
  (let ((proc (sb-ext:run-program bin args :search nil
                                           :environment env
                                           :output output
                                           :if-output-exists :supersede
                                           :error *error-output*)))
    (unless (zerop (sb-ext:process-exit-code proc))
      (error "~a ~{~a ~}failed with exit code ~d"
             bin args (sb-ext:process-exit-code proc)))))

(defun md5-of (path)
  (let ((out (with-output-to-string (s)
               (sb-ext:run-program "md5sum" (list path) :search t :output s))))
    (subseq out 0 32)))

(let ((only (or (sb-ext:posix-getenv "ONLY") ""))
      (tmp (format nil "/tmp/sed-3x3-rgs-~d.out" (sb-posix:getpid))))
  (multiple-value-bind (bin env) (impl-binary-and-env)
    (unwind-protect
         (loop for (name cli-args file bytes) in *cases*
               when (search only name)
                 do (let* ((path (namestring (merge-pathnames file *data-dir*)))
                           (args (append cli-args (list path)))
                           (sum (progn
                                  (run-once bin args env tmp)
                                  (prog1 (md5-of tmp) (delete-file tmp))))
                           (best-elapsed most-positive-double-float))
                      (dotimes (k *rounds*)
                        (let ((t0 (now)))
                          (run-once bin args env "/dev/null")
                          (let ((dt (- (now) t0)))
                            (when (< dt best-elapsed)
                              (setf best-elapsed dt)))))
                      (format t "~a~c~,2f~c~a~%"
                              name #\Tab (/ bytes 1d6 best-elapsed) #\Tab sum)
                      (finish-output)))
      (ignore-errors (delete-file tmp)))))

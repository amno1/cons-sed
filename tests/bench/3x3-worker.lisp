;;;; sed/tests/bench/3x3-worker.lisp -- in-process worker for 3x3.lisp.
;;;;
;;;; Runs :cons-sed/api substitution, filter, and transliteration cases over an
;;;; in-memory pinned buffer and emits:
;;;;   case<TAB>MB/s<TAB>checksum
;;;;
;;;; Environment:
;;;;   IMPL    scalar | simd-1t | simd
;;;;   DIR     path to sed/ tree
;;;;   ROUNDS  timed iterations per case (default: 5)
;;;;   ONLY    optional substring filter

(require :asdf)
(require :sb-posix)

(defvar *impl* (or (sb-ext:posix-getenv "IMPL") "simd"))
(defvar *dir* (or (sb-ext:posix-getenv "DIR")
                  (namestring
                   (truename
                    (merge-pathnames "../../" (directory-namestring *load-truename*))))))
(defvar *rounds* (parse-integer (or (sb-ext:posix-getenv "ROUNDS") "5")))

(let ((no-simd (sb-ext:posix-getenv "CONS_RE_NO_SIMD")))
  (when (and no-simd (plusp (length no-simd)))
    (asdf:initialize-output-translations
     `(:output-translations
       (t (,(merge-pathnames "sed-bench-scalar-fasl/"
                             (uiop:temporary-directory))
           :implementation))
       :ignore-inherited-configuration))))

(asdf:load-asd (merge-pathnames "cons-sed.asd" (pathname *dir*)))
(handler-bind ((warning #'muffle-warning)
               (sb-ext:compiler-note #'muffle-warning))
  (asdf:load-system :cons-sed/api :verbose nil))

;; (name op expr extra bytes threads-override)
(defparameter *cases*
  '(("subst 1->1  16MiB s/a/X/g"      :subst "s/a/X/g"              nil 16777216)
    ("subst lit   16MiB s/foobar/Q/g" :subst "s/foobar/QUX/g"         nil 16777216)
    ("subst /I    16MiB s/foobar/Q/I" :subst "s/foobar/QUX/gI"        nil 16777216)
    ("subst teddy 16MiB alt"          :subst "s/foo|bar|baz/HIT/g"     t  16777216)
    ("subst ere   16MiB [a-z]+99"     :subst "s/[a-z]+99/Z/g"          t  16777216)
    ("filter      16MiB /foobar/d"    :exec  "/foobar/d"              nil 16777216)
    ("y/a-z/A-Z/  16MiB translit"     :exec  "y/abcdefghijklmnopqrstuvwxyz/ABCDEFGHIJKLMNOPQRSTUVWXYZ/" nil 16777216)))

(defun now ()
  (multiple-value-bind (sec usec) (sb-ext:get-time-of-day)
    (+ sec (/ usec 1d6))))

(defun fnv1a-64 (buf len)
  (let ((h #xcbf29ce484222325))
    (declare (type (unsigned-byte 64) h))
    (dotimes (i len (format nil "~16,'0x" h))
      (setf h (logand #xffffffffffffffff
                      (* (logxor h (aref buf i)) #x100000001b3))))))

(defun build-input (size)
  "Deterministic 80-byte lowercase lines with periodic foobar/foo/bar/baz/99 tokens."
  (let ((buf (make-array size :element-type '(unsigned-byte 8)))
        (tags #("foobar" "foo" "bar" "baz"))
        (line 0)
        (pos 0))
    (loop while (< pos size)
          do (let* ((rem (- size pos))
                    (len (min 80 (1- rem)))
                    (n 0))
               (loop for i below len
                     do (setf (aref buf (+ pos i)) (+ 97 (mod (+ line i 3) 26))))
               (when (>= len 12)
                 (cond
                   ((zerop (mod line 40))
                    (let ((tag (svref tags (mod (floor line 40) 4))))
                      (dotimes (k (length tag))
                        (setf (aref buf (+ pos 10 k)) (char-code (char tag k))))))
                   ((zerop (mod line 17))
                    (setf (aref buf (+ pos 10)) (char-code #\9)
                          (aref buf (+ pos 11)) (char-code #\9)))))
               (incf pos len)
               (when (< pos size)
                 (setf (aref buf pos) 10)
                 (incf pos))
               (incf line)
               (incf n)))
    buf))

(let ((only (or (sb-ext:posix-getenv "ONLY") ""))
      (threads (if (string= *impl* "simd") 8 1))
      (buf-cache (make-hash-table :test 'eql))
      (null-fd (sb-posix:open "/dev/null" sb-posix:o-wronly)))
  (unwind-protect
       (dolist (c *cases*)
         (destructuring-bind (name kind expr ere-p size) c
           (when (search only name)
             (let* ((buf (or (gethash size buf-cache)
                             (setf (gethash size buf-cache) (build-input size))))
                    (prog (sed.api:compile-script expr :regexp-extended ere-p :utf8 nil))
                    (spec (sed.api:sed-program-fast-subst prog))
                    (regs (if (and spec (sed.api::sspec-regex-p spec))
                              (sed.api:make-regexp-registers (sed.api::sspec-regexp spec))
                              (make-array 2 :element-type 'fixnum :initial-element -1)))
                    (slab (sed.api:make-out-slab
                           :buf (make-array (max 256 size) :element-type '(unsigned-byte 8))))
                    (sum (sb-sys:with-pinned-objects (buf)
                           (let ((sap (sb-sys:vector-sap buf)))
                             (cond
                               ((eq kind :subst)
                                (sed.api:sed-subst-chunk spec sap 0 size slab regs)
                                (fnv1a-64 (sed.api:slab-buf slab) (sed.api:slab-len slab)))
                               (t
                                (let ((tpath (format nil "/tmp/sed-3x3-chk-~d.bin" (sb-posix:getpid))))
                                  (unwind-protect
                                       (progn
                                         (let ((fd (sb-posix:open tpath
                                                                  (logior sb-posix:o-wronly
                                                                          sb-posix:o-creat
                                                                          sb-posix:o-trunc)
                                                                  #o600)))
                                           (unwind-protect
                                                (sed.api:dispatch-program prog sap size fd :threads 1)
                                             (sb-posix:close fd)))
                                         (with-open-file (in tpath :direction :input
                                                                   :element-type '(unsigned-byte 8))
                                           (let* ((sz (file-length in))
                                                  (out (make-array sz :element-type '(unsigned-byte 8))))
                                             (read-sequence out in)
                                             (fnv1a-64 out sz))))
                                    (ignore-errors (delete-file tpath)))))))))
                    (best-elapsed most-positive-double-float))
               ;; Warmup once, then measure *rounds*
               (sb-sys:with-pinned-objects (buf)
                 (let ((sap (sb-sys:vector-sap buf)))
                   (sed.api:dispatch-program prog sap size null-fd :threads threads)
                   (dotimes (k *rounds*)
                     (let ((t0 (now)))
                       (sed.api:dispatch-program prog sap size null-fd :threads threads)
                       (let ((dt (- (now) t0)))
                         (when (< dt best-elapsed)
                           (setf best-elapsed dt)))))))
               (format t "~a~c~,2f~c~a~%"
                       name #\Tab (/ size 1d6 best-elapsed) #\Tab sum)
               (finish-output)))))
    (sb-posix:close null-fd)))

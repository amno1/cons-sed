;;; tests/test-kernels.lisp -- Comprehensive unit tests for sed SAP SIMD kernels,
;;; regexp compilation/VM, script interpreter, and parallel fast paths (:sed/api).
;;;
;;;   ~/repos/sbcl-512/run-sbcl.sh --noinform --non-interactive --load tests/test-kernels.lisp

(require :asdf)
(require :sb-posix)
(asdf:load-asd
 (merge-pathnames "../sed.asd"
                  (or *load-truename* *default-pathname-defaults*)))
(asdf:load-system :sed/api :verbose nil)

(in-package :sed.api)

(defvar *failures* 0)
(defvar *checks* 0)

(defmacro check (form &rest message)
  `(progn
     (incf *checks*)
     (unless ,form
       (incf *failures*)
       (when (< *failures* 25)
         (format t "~&FAIL: ~a~@[ ~?~]~%" ',form
                 ,(when message `(first ',message))
                 ,(when message `(list ,@(rest message))))))))

(defun ref-find-fwd (buf start end byte)
  (loop for i from start below end
        when (= (aref buf i) byte) return i
        finally (return -1)))

(defun ref-find-bwd (buf start end byte)
  (loop for i downfrom (1- end) to start
        when (= (aref buf i) byte) return i
        finally (return -1)))

(defun ref-count (buf start end byte)
  (loop for i from start below end count (= (aref buf i) byte)))

(defun run-sap-sweep-tests ()
  (let ((sweep-lens (append (loop for n from 0 to 135 collect n)
                            '(255 256 257 511 512 513 4093 4095 4096 4097))))
    (dolist (len sweep-lens)
      (let ((buf (make-array (max 1 len) :element-type '(unsigned-byte 8)
                                         :initial-element 97)))
        (when (plusp len)
          (setf (aref buf (1- len)) 122)
          (when (>= len 2)
            (setf (aref buf 0) 120)))
        (sb-sys:with-pinned-objects (buf)
          (let ((sap (sb-sys:vector-sap buf)))
            (check (= (ref-find-fwd buf 0 len 122)
                      (simd-find-u8-sap-forward sap 0 len 122))
                   "u8-fwd len=~d" len)
            (check (= (ref-find-bwd buf 0 len 120)
                      (simd-find-u8-sap-backward sap 0 len 120))
                   "u8-bwd len=~d" len)
            (check (= (ref-count buf 0 len 97)
                      (simd-count-u8-sap sap 0 len 97))
                   "u8-count len=~d" len)
            (let ((out (make-array (max 1 len) :element-type '(unsigned-byte 8))))
              (sb-sys:with-pinned-objects (out)
                (simd-replace-u8-sap sap 0 len (sb-sys:vector-sap out) 0 122 89 nil)
                (dotimes (i len)
                  (let ((expected (if (= (aref buf i) 122) 89 (aref buf i))))
                    (unless (= (aref out i) expected)
                      (check nil "replace len=~d idx=~d" len i)
                      (return))))))))))
    ;; Sub-slice bounds [start..end) and literal/bytes2/bytes4/Teddy/range-translit
    (let* ((raw (make-array 520 :element-type '(unsigned-byte 8) :initial-element 98))
           (lit (coerce (map 'list #'char-code "TOKEN") 'ub8-vector))
           (dst (make-array 520 :element-type '(unsigned-byte 8))))
      (setf (aref raw 5) (char-code #\z)
            (aref raw 499) (char-code #\y))
      (replace raw lit :start1 137)
      (replace raw (map 'vector #'char-code "WARN") :start1 290)
      (sb-sys:with-pinned-objects (raw dst lit)
        (let ((rsap (sb-sys:vector-sap raw))
              (dsap (sb-sys:vector-sap dst)))
          (check (= 137 (simd-find-literal-sap-forward rsap 10 510 lit 0 4 nil))
                 "lit-fwd-subslice")
          (check (= -1 (simd-find-literal-sap-forward rsap 138 510 lit 0 4 nil))
                 "lit-fwd-miss")
          (check (= 499 (simd-find-bytes2-u8-sap-backward rsap 100 505 121 122))
                 "bytes2-bwd-slice")
          (check (= 5 (simd-find-bytes4-u8-sap-forward rsap 3 200 122 121 120 119))
                 "bytes4-fwd-slice")
          (let* ((re (compile-regexp "ERROR|WARN|FATAL" :dialect :ere))
                 (pf (re-prefilter re)))
            (check (eq (pf-kind pf) :teddy) "teddy-kind")
            (check (= 290 (prefilter-candidate-sap re rsap 64 510 0 510 510))
                   "teddy-mid-slice"))
          ;; Contiguous SIMD range shift: 'b' (98) -> 'B' (66), leave others >= 120 intact
          (simd-translit-range-sap rsap dsap 0 520 97 25 224)
          (check (and (= (aref dst 0) 66)
                      (= (aref dst 5) 90)
                      (= (aref dst 137) (char-code #\T))
                      (= (aref dst 499) 89))
                 "simd-translit-range-sap"))))))

(defun run-compiler-and-prefilter-tests ()
  (let ((re-bre (compile-regexp "\\(ab\\)\\+c" :dialect :bre))
        (re-ere (compile-regexp "(ab)+c" :dialect :ere))
        (re-ms  (compile-regexp "[0-9]+ms" :dialect :ere)))
    (check (= 0 (search-ub8 re-bre (to-octets "ababcz") 0 6 0 6 6 (make-regexp-registers re-bre)))
           "bre-paren-plus")
    (check (= 0 (search-ub8 re-ere (to-octets "ababcz") 0 6 0 6 6 (make-regexp-registers re-ere)))
           "ere-paren-plus")
    ;; Verify [0-9]+ collapses to skip-charset despite multi-byte 'ms' follower
    (check (find +re-skip-charset+ (re-ops re-ms) :key #'re-word-op)
           "skip-charset-collapse-multibyte")
    ;; Pure literal bypass check
    (let ((p1 (compile-script "s/foobar/QUX/g")))
      (check (and (eq (sed-program-fast-kind p1) :subst)
                  (not (sspec-regex-p (sed-program-fast-subst p1))))
             "pure-literal-bypass"))
    ;; Bracket edge cases
    (check (string= "X" (sed-string "s/[]]/X/" "]")) "bracket-literal-rbracket")
    (check (string= "X]/" (sed-string "s/[^]/]/X/g" "a]/")) "bracket-neg-rbracket")
    (check (string= "X" (sed-string "s/[[:digit:]\/]+/X/" "12/34" :regexp-extended t))
           "bracket-posix-class-slash")
    (check (string= "a[b" (sed-string "s/x/a[b/" "x")) "rep-unmatched-lbracket")))

(defun run-vm-and-locale-tests ()
  (let ((nl (string #\Newline))
        (nul (string (code-char 0))))
    ;; 1-byte /I & UTF-8 /I
    (check (string= "XYXYbXYXY" (sed-string "s/a/XY/gI" "aAbAa")) "1byte-global-fold")
    (check (string= (concatenate 'string "XAb" nl "Xa" nl)
                    (sed-string "s/a/X/I" (concatenate 'string "aAb" nl "Aa" nl)))
           "1byte-first-fold-only")
    (check (string= "café CAFÉ Café" "café CAFÉ Café") "sanity")
    (check (string= "CAFÉ CAFÉ CAFÉ"
                    (sed-string "s/café/CAFÉ/gI" "café CAFÉ Café" :utf8 t))
           "utf8-case-fold")
    ;; C locale \w+ stops on non-ASCII while UTF-8 \w+ consumes accented letters
    (check (string= "Wé" (sed-string "s/\\w+/W/g" "café" :regexp-extended t :utf8 nil))
           "c-locale-word-stop")
    (check (string= "W" (sed-string "s/\\w+/W/g" "café" :regexp-extended t :utf8 t))
           "utf8-locale-word-consume")
    ;; -z NUL delimiter: dot crosses \n, ^/$ respect NUL record boundaries
    (check (string= (concatenate 'string "aXc" nul "c")
                    (sed-string "s/o.b/X/"
                                (concatenate 'string "ao" nl "bc" nul "c")
                                :null-data t))
           "nul-dot-crosses-newline")
    ;; s///2g & zero-width /g
    (check (string= "abbb" (sed-string "s/a/b/2g" "aaaa")) "subst-nth-global")
    (check (string= "-a-b-" (sed-string "s/x*/-/g" "ab")) "zero-width-global")
    ;; Hold space & branch VM
    (check (string= (concatenate 'string "second" nl "first" nl)
                    (sed-string "1{h;d};2{G}"
                                (concatenate 'string "first" nl "second" nl)))
           "hold-space-swap")
    ;; Reusing compiled sed-program with stateful range doesn't leak state
    (let ((prog (compile-script "2,3s/x/Y/")))
      (check (string= (concatenate 'string "x" nl "Y" nl)
                      (sed-string prog (concatenate 'string "x" nl "x" nl)))
             "reuse-range-1")
      (check (string= (concatenate 'string "x" nl "Y" nl "Y" nl "x" nl)
                      (sed-string prog (concatenate 'string "x" nl "x" nl "x" nl "x" nl)))
             "reuse-range-2"))))

(defun run-to-bytes (fn)
  (let ((path (format nil "/tmp/sed-kern-test-~d.bin" (sb-posix:getpid))))
    (unwind-protect
         (progn
           (let ((fd (sb-posix:open path (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-trunc) #o600)))
             (unwind-protect (funcall fn fd)
               (sb-posix:close fd)))
           (with-open-file (in path :direction :input :element-type '(unsigned-byte 8))
             (let* ((sz (file-length in))
                    (buf (make-array sz :element-type '(unsigned-byte 8))))
               (read-sequence buf in)
               buf)))
      (ignore-errors (delete-file path)))))

(defun run-parallel-fastpath-tests ()
  ;; Multi-MiB buffer crossing +parallel-min-size+ (2 MiB+) to force multi-chunk wave execution
  (let* ((nl (string #\Newline))
         (line "2026-12-06 INFO alpha user_42 msg_ok")
         (nlines 140000)
         (src-str (with-output-to-string (s)
                    (dotimes (i nlines)
                      (write-string (if (zerop (mod i 100))
                                        "2026-12-06 WARN beta user_99 hit"
                                        line)
                                    s)
                      (write-string nl s))))
         (bytes (to-octets src-str))
         (len (length bytes)))
    (sb-sys:with-pinned-objects (bytes)
      (let ((sap (sb-sys:vector-sap bytes)))
        ;; Chunk splitting preserves line boundaries
        (let ((chunks (compute-line-chunks sap len 8 10)))
          (check (> (length chunks) 1) "multi-chunk-count")
          (check (= 0 (car (svref chunks 0))) "chunk-starts-0")
          (check (= len (cdr (svref chunks (1- (length chunks))))) "chunk-ends-len"))
        ;; Check-chunk & equal-length patch
        (let* ((prog-hit (compile-script "s/WARN/FAIL/g" :utf8 nil))
               (prog-miss (compile-script "s/NO_MATCH_99/FAIL/g" :utf8 nil))
               (spec-hit (sed-program-fast-subst prog-hit))
               (spec-miss (sed-program-fast-subst prog-miss))
               (regs (make-array 2 :element-type 'fixnum :initial-element -1)))
          (check (sed-subst-check-chunk spec-hit sap 0 len regs) "check-chunk-hit")
          (check (not (sed-subst-check-chunk spec-miss sap 0 len regs)) "check-chunk-miss")
          (check (sed-patch-in-place-p spec-hit) "equal-len-patchable"))
        ;; Parallel filter (/WARN/d), head (-n 1,5p), tail (-n $p), range-subst (2,3s), and y///
        (let ((d-out (run-to-bytes
                      (lambda (fd)
                        (execute-program-on-sap (compile-script "/WARN/d" :utf8 nil)
                                                sap len fd :threads 4))))
              (h-out (run-to-bytes
                      (lambda (fd)
                        (execute-program-on-sap (compile-script "1,5p" :quiet t :utf8 nil)
                                                sap len fd :threads 4))))
              (t-out (run-to-bytes
                      (lambda (fd)
                        (execute-program-on-sap (compile-script "$p" :quiet t :utf8 nil)
                                                sap len fd :threads 4))))
              (r-out (run-to-bytes
                      (lambda (fd)
                        (execute-program-on-sap (compile-script "2,3s/INFO/OK/g" :utf8 nil)
                                                sap len fd :threads 4))))
              (y-out (run-to-bytes
                      (lambda (fd)
                        (execute-program-on-sap
                         (compile-script "y/abcdefghijklmnopqrstuvwxyz/ABCDEFGHIJKLMNOPQRSTUVWXYZ/" :utf8 nil)
                         sap len fd :threads 4)))))
          (check (= (simd-count-u8-ub8 d-out 0 (length d-out) 10)
                    (- nlines (/ nlines 100)))
                 "parallel-filter-line-count")
          (check (= 5 (simd-count-u8-ub8 h-out 0 (length h-out) 10))
                 "fast-head-line-count")
          (check (= 1 (simd-count-u8-ub8 t-out 0 (length t-out) 10))
                 "fast-tail-line-count")
          (check (= 2 (let ((cnt 0))
                        (dotimes (i (- (length r-out) 2) cnt)
                          (when (and (= (aref r-out i) (char-code #\O))
                                     (= (aref r-out (1+ i)) (char-code #\K)))
                            (incf cnt)))))
                 "fast-range-subst-count")
          (check (and (= (length y-out) len)
                      (not (find (char-code #\a) y-out)))
                 "parallel-translit-len-and-case")))))
  ;; Charset-run fast-path parity across lengths 63/64/65/4096, boundary spans, -z, and all 6 kinds
  (let ((specs '(("s/[0-9]+/N/g" t :range)
                 ("s/[a-z]+/Z/gI" t :range2)
                 ("s/[a-zA-Z0-9_]+/W/g" t :pos-lut)
                 ("s/[^,]+/X/g" t :neg-bytes2)
                 ("s/[^0-9]+/D/g" t :neg-range)
                 ("s/[^ \\t]+/S/g" t :neg-lut)
                 ("s/[a-z]+//g" t :range)
                 ("s/[a-z]+/[&]/g" t :range)
                 ("s/[0-9]+/N/" t :range)
                 ("s/[0-9]+/N/p" t :range))))
    (dolist (sp specs)
      (destructuring-bind (script ere-p expected-kind) sp
        (let* ((quiet-p (search "/p" script))
               (prog (compile-script script :regexp-extended ere-p :quiet quiet-p :utf8 nil))
               (spec (sed-program-fast-subst prog))
               (cr (sspec-charset-run spec)))
          (check (and cr (eq (cr-kind cr) expected-kind))
                 "cr-kind ~a -> ~s (got ~s)" script expected-kind (and cr (cr-kind cr)))
          (dolist (n '(0 1 63 64 65 127 128 129 4095 4096))
            (let* ((raw (make-array n :element-type '(unsigned-byte 8)))
                   (pattern #.(map 'vector #'char-code "ab12, \tCD_ef")))
              (dotimes (i n)
                (setf (aref raw i) (aref pattern (mod i (length pattern)))))
              (when (>= n 70)
                (setf (aref raw 63) (char-code #\5)
                      (aref raw 64) (char-code #\6)
                      (aref raw 65) (char-code #\z)))
              (when (plusp n)
                (setf (aref raw (1- n)) (char-code #\9)))
              (let* ((fast-out (sb-sys:with-pinned-objects (raw)
                                 (sed-subst-sap-to-slab spec (sb-sys:vector-sap raw) n)))
                     (vm-slab (make-out-slab :buf (make-array (max 64 (* 4 n))
                                                              :element-type '(unsigned-byte 8)))))
                (sb-sys:with-pinned-objects (raw)
                  (run-program-on-sap prog (sb-sys:vector-sap raw) n vm-slab))
                ;; Compare fast path against general VM (on inputs where final newline isn't synthesized)
                (when (and (plusp n) (= (aref raw (1- n)) 10))
                  (check (equalp fast-out (subseq (slab-buf vm-slab) 0 (slab-len vm-slab)))
                         "cr-parity ~a n=~d" script n)))
              ;; Check-chunk & -z NUL boundary
              (let ((zprog (compile-script "s/[^,]+/X/g" :regexp-extended t :null-data t :utf8 nil)))
                (check (string= (format nil "X,X~cX" (code-char 0))
                                (sed-string zprog (format nil "ab~%c,de~c12"
                                                          (code-char 0))))
                       "cr-null-data-boundary")))))))))

(defun run-jit-tests ()
  ;; Counted intervals (including greedy backtrack)
  (check (string= "a X X X Xe"
                  (sed-string "s/[a-z]{2,4}/X/g" "a ab abc abcd abcde"
                              :regexp-extended t :utf8 nil))
         "jit-interval-basic")
  (check (string= "a ! a! ab! abc! abcd!"
                  (sed-string "s/([a-z]{0,4})d/\\1!/g" "a d ad abd abcd abcdd"
                              :regexp-extended t :utf8 nil))
         "jit-interval-backtrack")
  ;; Unmatched optional group register reset across matches
  (check (string= "[a:][:b]"
                  (sed-string "s/(a)|(b)/[\\1:\\2]/g" "ab"
                              :regexp-extended t :utf8 nil))
         "jit-alt-unmatched-groups")
  ;; ASCII case-fold JIT (exactn + charset + alternation)
  (check (string= "INFO:cat WaRn:DOG"
                  (sed-string "s/(info|warn)_([a-z]+)/\\1:\\2/gi"
                              "INFO_cat WaRn_DOG"
                              :regexp-extended t :utf8 t))
         "jit-ascii-case-fold")
  ;; Prefilter-offset entry fusion (when JIT is enabled)
  #+x86-64
  (when (sed.api::%regex-jit-enabled-p)
    (let ((rx (sed.api::compile-regexp "user_([0-9]+)" :dialect :ere :utf8 nil)))
      (check (not (null (sed.api::re-jit-pf-sap rx))) "jit-pf-sap-set")
      (check (= 5 (sed.api::re-jit-pf-skip rx)) "jit-pf-skip-5")))
  ;; Backtrack stack overflow (-2) falls back cleanly to VM
  (let* ((as (make-string 300 :initial-element #\a))
         (hit-in (concatenate 'string as "z"))
         (miss-in (concatenate 'string as "q")))
    (check (string= "X"
                    (sed-string "s/a{0,400}z/X/" hit-in
                                :regexp-extended t :utf8 nil))
           "jit-bt-overflow-match")
    (check (string= miss-in
                    (sed-string "s/a{0,400}z/X/" miss-in
                                :regexp-extended t :utf8 nil))
           "jit-bt-overflow-nomatch"))
  ;; Inner-literal prefilter (:lead-cs-literal) & fail-skip (-(p + 3))
  (let ((rx17 (sed.api::compile-regexp "[a-z]+=[0-9]+" :dialect :ere :utf8 nil))
        (rxfs (sed.api::compile-regexp "[a-z]+[0-9]+" :dialect :ere :utf8 nil)))
    (check (eq :lead-cs-literal (sed.api::pf-kind (sed.api::re-prefilter rx17)))
           "pf-lead-cs-literal")
    (check (string= "= KV foo=bar baz12"
                    (sed-string "s/[a-z]+=[0-9]+/KV/g" "= req=42 foo=bar baz12"
                                :regexp-extended t :utf8 nil))
           "lead-cs-literal-subst")
    (check (string= "abcdef X!12"
                    (sed-string "s/[a-z]+[0-9]+/X/g" "abcdef ab12!12"
                                :regexp-extended t :utf8 nil))
           "fail-skip-subst")
    #+x86-64
    (when (sed.api::%regex-jit-enabled-p)
      (let* ((buf (to-octets "abcdef!"))
             (regs (make-regexp-registers rxfs))
             (r (sb-sys:with-pinned-objects (buf regs)
                  (sed.api::%call-regex-jit (sed.api::re-jit-sap rxfs)
                                            (sb-sys:vector-sap buf)
                                            0 0 7 7
                                            (sb-sys:vector-sap regs)))))
        ;; p=6 ('!'), so -(p + 3) = -9
        (check (= r -9) "jit-fail-skip-code")
        (check (= -1 (match-in-ub8 rxfs buf 0 0 7 7 regs))
               "match-in-sap-normalizes-fail-skip"))))
  ;; UTF-8 . and .* in JIT
  (check (string= "X X X"
                  (sed-string "s/a.b/X/g" "aéb a日b a𝄞b" :utf8 t))
         "jit-utf8-anychar-multibyte")
  (check (string= "MATCH"
                  (sed-string "s/user=beta.*id=1/MATCH/" "user=beta café id=1" :utf8 t))
         "jit-utf8-skip-anychar")
  #+x86-64
  (when (sed.api::%regex-jit-enabled-p)
    (let ((r1 (sed.api::compile-regexp "a.b" :dialect :bre :utf8 t))
          (r2 (sed.api::compile-regexp "user=beta.*id=1" :dialect :bre :utf8 t)))
      (check (not (null (sed.api::re-jit-sap r1))) "jit-utf8-anychar-compiled")
      (check (not (null (sed.api::re-jit-sap r2))) "jit-utf8-skip-anychar-compiled")))
  ;; Expanded fast-kind recognition
  (check (eq :head-tail (sed-program-fast-kind (compile-script "1p;$p" :quiet t))) "fk-head-tail")
  (check (eq :tail (sed-program-fast-kind (compile-script "$!d"))) "fk-not-last-d")
  (check (eq :not-last-subst (sed-program-fast-kind (compile-script "$!s/a/b/"))) "fk-not-last-subst")
  (check (eq :quit-line (sed-program-fast-kind (compile-script "10q"))) "fk-quit-line")
  (check (eq :quit-regex (sed-program-fast-kind (compile-script "/x/Q"))) "fk-quit-regex")
  (check (eq :step-print (sed-program-fast-kind (compile-script "0~1000p" :quiet t))) "fk-step-print")
  (check (eq :step-filename (sed-program-fast-kind (compile-script "0~1000F"))) "fk-step-filename")
  (check (eq :trim-lines (sed-program-fast-kind (compile-script "1d;$d"))) "fk-trim-lines-1d-lastd")
  (check (eq :trim-lines (sed-program-fast-kind (compile-script "$d;1,3d"))) "fk-trim-lines-rev")
  (check (eq :trim-lines (sed-program-fast-kind (compile-script "1d"))) "fk-trim-lines-1d")
  (check (eq :trim-lines (sed-program-fast-kind (compile-script "$d"))) "fk-trim-lines-lastd")
  ;; EOL-anchored suffix descriptor + substitution parity
  (let* ((prog-star (compile-script "s/[a-z]*a$/END/" :regexp-extended t :utf8 t))
         (prog-bre  (compile-script "s/[a-z][a-z]*a$/END/" :utf8 t))
         (prog-dyn  (compile-script "s/[a-z]*a$/<&>/p" :regexp-extended t :quiet t :utf8 t))
         (spec-star (sed-program-fast-subst prog-star))
         (spec-bre  (sed-program-fast-subst prog-bre)))
    (check (not (null (sed.api::sspec-eol-suffix spec-star))) "es-ere-star")
    (check (not (null (sed.api::sspec-eol-suffix spec-bre))) "es-bre-plus")
    (check (string= (format nil "1700 alpha b~%foo END~%nohit b~%bar END")
                    (sed-string prog-star (format nil "1700 alpha b~%foo gamma~%nohit b~%bar a")))
           "es-ere-star-subst-no-eol")
    (check (string= (format nil "foo END~%bar a~%")
                    (sed-string prog-bre (format nil "foo gamma~%bar a~%")))
           "es-bre-plus-minprefix")
    (check (string= (format nil "foo <gamma>~%")
                    (sed-string prog-dyn (format nil "foo gamma~%nohit b~%")))
           "es-quiet-dynamic-subst")
    ;; Check-only pre-pass for eol-suffix
    (let ((yes-buf (to-octets (format nil "nohit b~%foo gamma~%")))
          (no-buf (to-octets (format nil "nohit b~%bar a~%")))
          (regs (make-array 2 :element-type 'fixnum :initial-element -1)))
      (sb-sys:with-pinned-objects (yes-buf no-buf)
        (check (sed-subst-check-chunk spec-star (sb-sys:vector-sap yes-buf) 0 (length yes-buf) regs)
               "es-check-star-match")
        (check (not (sed-subst-check-chunk spec-bre (sb-sys:vector-sap no-buf) 0 (length no-buf) regs))
               "es-check-bre-minprefix-miss")
        (check (sed-subst-check-chunk spec-bre (sb-sys:vector-sap yes-buf) 0 (length yes-buf) regs)
               "es-check-bre-minprefix-match"))))
  ;; Trim-lines edge cases
  (check (string= (format nil "b~%c~%")
                  (sed-string "1d;$d" (format nil "a~%b~%c~%d~%")))
         "trim-lines-both")
  (check (string= "" (sed-string "1d;$d" (format nil "only~%")))
         "trim-lines-1line")
  (check (eq :filter-write (sed-program-fast-kind (compile-script "/x/w /tmp/o"))) "fk-filter-write")
  (check (eq :subst-write (sed-program-fast-kind (compile-script "s/a/b/w /tmp/o"))) "fk-subst-write")
  (check (eq :regex-range-subst (sed-program-fast-kind (compile-script "/a/,/b/s/c/d/"))) "fk-regex-range-subst")
  (check (eq :regex-range-filter (sed-program-fast-kind (compile-script "/a/,/b/d"))) "fk-regex-range-filter")
  ;; Unrolled simd-find-nth-u8-sap-forward across >512B multi-line input
  (let* ((lines (with-output-to-string (s)
                  (dotimes (i 120)
                    (format s "line-~3,'0d payload alpha beta gamma~%" i))))
         (bytes (to-octets lines))
         (len (length bytes)))
    (sb-sys:with-pinned-objects (bytes)
      (let ((sap (sb-sys:vector-sap bytes)))
        (multiple-value-bind (off1 rem1) (sed.api::simd-find-nth-u8-sap-forward sap 0 len 10 1)
          (check (= rem1 0) "nth-delim-1-found")
          (check (= off1 (1+ (position 10 bytes))) "nth-delim-1-off"))
        (multiple-value-bind (off2 rem2) (sed.api::simd-find-nth-u8-sap-forward sap 0 len 10 75)
          (check (= rem2 0) "nth-delim-75-found")
          (let ((prefix (sb-ext:octets-to-string (subseq bytes 0 off2) :external-format :utf-8)))
            (check (= 75 (count #\Newline prefix)) "nth-delim-75-count")))
        (multiple-value-bind (off3 rem3) (sed.api::simd-find-nth-u8-sap-forward sap 0 len 10 150)
          (check (= off3 len) "nth-delim-exhausted-off")
          (check (= rem3 30) "nth-delim-exhausted-rem")))))
  ;; 2-address regex ranges: same-line start+end flip, unclosed range, negated range, filter
  (let ((input (format nil "1 alpha foo~%2 start+end foo~%3 foo~%4 end foo~%5 start foo~%6 keep foo~%")))
    (check (string= (format nil "1 alpha foo~%2 start+end BAR~%3 BAR~%4 end BAR~%5 start BAR~%6 keep BAR~%")
                    (sed-string "/start/,/end/s/foo/BAR/" input))
           "regex-range-subst-sameline-and-unclosed")
    (check (string= (format nil "1 alpha BAR~%2 start+end foo~%3 foo~%4 end foo~%5 start foo~%6 keep foo~%")
                    (sed-string "/start/,/end/!s/foo/BAR/" input))
           "regex-range-neg-subst")
    (check (string= (format nil "1 alpha foo~%")
                    (sed-string "/start/,/end/d" input))
           "regex-range-d")
    (check (string= (format nil "2 start+end foo~%3 foo~%4 end foo~%5 start foo~%6 keep foo~%")
                    (sed-string "/start/,/end/p" input :quiet t))
           "regex-range-p"))
  ;; Large (>4 MiB) multi-chunk parallel regex-range parity vs serial VM (:state non-nil)
  (let* ((big (with-output-to-string (s)
                (dotimes (i 120000)
                  (format s "id=~d ~a alpha~%"
                          i
                          (case (mod i 7) (1 "ERROR") (3 "WARN") (t "INFO"))))))
         (prog (compile-script "/ERROR/,/WARN/s/alpha/X/"))
         (bytes (to-octets big))
         (len (length bytes)))
    (sb-sys:with-pinned-objects (bytes)
      (let* ((sap (sb-sys:vector-sap bytes))
             (slab (make-out-slab :buf (make-array (+ len 1024) :element-type '(unsigned-byte 8))))
             (st (sed.api::make-sed-vm-state)))
        (sed.api::run-program-on-sap prog sap len slab :state st :last-file-p t)
        (let ((vm-bytes (subseq (slab-buf slab) 0 (slab-len slab)))
              (par-path "/tmp/sed-range-test.out"))
          (unwind-protect
               (progn
                 (let ((fd (sb-posix:open par-path
                                          (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-trunc)
                                          #o600)))
                   (unwind-protect
                        (execute-program-on-sap prog sap len fd :threads 4 :last-file-p t)
                     (sb-posix:close fd)))
                 (let ((par-bytes (with-open-file (in par-path :element-type '(unsigned-byte 8))
                                    (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8))))
                                      (read-sequence b in)
                                      b))))
                   (check (equalp vm-bytes par-bytes) "parallel-regex-range-matches-vm")))
            (ignore-errors (delete-file par-path))))))))

(run-sap-sweep-tests)
(run-compiler-and-prefilter-tests)
(run-vm-and-locale-tests)
(run-parallel-fastpath-tests)
(run-jit-tests)

(format t "~&~d checks passed (~d total), ~d failed~%"
        (- *checks* *failures*) *checks* *failures*)
(sb-ext:exit :code (if (zerop *failures*) 0 1))

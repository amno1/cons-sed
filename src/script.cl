;;; script.cl --- sed script parser, fast-path detection, and general cycle VM

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Parses GNU/POSIX sed scripts (addresses, ranges, commands, blocks, labels)
;; into a `sed-program'.  Single unaddressed s/// programs automatically compile
;; to a `subst-spec' fast path (`sed-subst-chunk' / `sed-subst-sap-parallel').
;; All other scripts run through the general byte-oriented sed cycle VM.

;;; Code:

(in-package :sed.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (ftype (function (fixnum) (values (or null ub8-vector) t)) read-all-fd))

(defconstant +o-cloexec+ #+linux #x80000 #-linux 0)
(defparameter *sed-compat-version* '(4 9))

(defun %parse-version-tuple (str)
  "Parse dotted version string STR (e.g. \"4.8.1\") into a list of integers."
  (declare (type string str)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((trimmed (string-trim '(#\Space #\Tab) str)))
    (when (zerop (length trimmed))
      (return-from %parse-version-tuple '(4 0)))
    (loop with len = (length trimmed)
          with pos = 0
          while (< pos len)
          collect (let ((dot (or (position #\. trimmed :start pos) len)))
                    (multiple-value-bind (n end)
                        (parse-integer trimmed :start pos :end dot :junk-allowed t)
                      (unless (and n (= end dot) (>= n 0))
                        (error 'sed-script-error
                               :message (format nil "invalid version `~a'" trimmed)))
                      (setf pos (if (< dot len) (1+ dot) len))
                      n)))))

(defun %version-greater-p (req have)
  (loop for r-tail = req then (cdr r-tail)
        for h-tail = have then (cdr h-tail)
        while (or r-tail h-tail)
        for r of-type fixnum = (or (car r-tail) 0)
        for h of-type fixnum = (or (car h-tail) 0)
        do (cond ((> r h) (return t))
                 ((< r h) (return nil)))
        finally (return nil)))

(defun %run-shell-command (cmd-bytes)
  "Execute CMD-BYTES via /bin/sh -c using conslib.common:spawn-process.
Returns (VALUES STDOUT-UB8-VECTOR EXIT-CODE)."
  (declare (type ub8-vector cmd-bytes)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; Truncate at embedded NUL to match C popen(3) and spawn-process invariants.
  (let* ((nul (position 0 cmd-bytes))
         (clean (if nul (subseq cmd-bytes 0 nul) cmd-bytes))
         (read-fd -1)
         (write-fd -1))
    (sb-alien:with-alien ((fds (array sb-alien:int 2)))
      (let ((sap (sb-alien:alien-sap fds)))
        (when (< (%pipe2 sap +o-cloexec+) 0)
          (error "pipe2 failed: ~a" (strerror (errno))))
        (setf read-fd (sb-sys:signed-sap-ref-32 sap 0)
              write-fd (sb-sys:signed-sap-ref-32 sap 4))))
    (unwind-protect
         (multiple-value-bind (pid stage err warnings)
             (spawn-process (list "/bin/sh" "-c" clean)
                            :flags +spawn-reset-signals+
                            :fd-ops (list (cons write-fd 1))
                            :wait nil)
           (declare (ignore warnings))
           (%close write-fd)
           (setf write-fd -1)
           (unless pid
             (error "couldn't execute shell command (~a): ~a" stage (strerror err)))
           (multiple-value-bind (out rerr) (read-all-fd read-fd)
             (%close read-fd)
             (setf read-fd -1)
             (multiple-value-bind (status sig werr) (wait-process pid)
               (declare (ignore sig werr))
               (when rerr
                 (error "read error from command: ~a" (strerror rerr)))
               (values (or out (make-array 0 :element-type '(unsigned-byte 8)))
                       (or status 0)))))
      (when (>= write-fd 0) (%close write-fd))
      (when (>= read-fd 0) (%close read-fd)))))

;;; Data structures

(defstruct (sed-addr (:copier nil))
  ;; :line, :last, :step, :regex, :rel-offset, :rel-step
  (kind :line :type symbol)
  (n1 0 :type fixnum)
  (n2 0 :type fixnum)
  (regexp nil))

;; The generated EQUALP method compares the CHARACTER slot generically.
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
(defstruct (sed-cmd (:copier nil))
  (addr1 nil :type (or null sed-addr))
  (addr2 nil :type (or null sed-addr))
  (negated nil :type boolean)
  (op #\Space :type character)
  (arg nil)                             ; subst-spec, y-spec, target index, text bytes, etc.
  (label nil)                           ; name of the label a b, t or T jumps to
  (exit-code 0 :type fixnum))
(declaim (sb-ext:unmuffle-conditions sb-ext:compiler-note))

(defstruct (y-spec (:conc-name yspec-) (:copier nil))
  "Compiled transliteration table for y///."
  (byte-only-p t :type boolean)
  (lut (make-array 256 :element-type '(unsigned-byte 8)) :type ub8-vector)
  (map-table nil)
  (range-lo 0 :type (unsigned-byte 8))
  (range-hi 0 :type (unsigned-byte 8))
  (range-delta 0 :type (signed-byte 16))
  (contiguous-p nil :type boolean))

(defstruct (sed-program (:copier nil))
  (commands #() :type simple-vector)
  (fast-subst nil :type (or null subst-spec))
  (fast-kind nil :type symbol)          ; nil, :subst, :subst-write, :filter, :filter-write, :translit, :head, :tail, :head-tail, :trim-lines, :range-subst, :regex-range-subst, :regex-range-filter, :not-last-subst, :quit-line, :quit-regex, :step-print, :step-filename
  (fast-data nil)
  (quiet-p nil :type boolean)
  (dialect :bre :type (member :bre :ere))
  (posix nil :type boolean)
  (utf8 t :type boolean)
  (line-delim 10 :type (unsigned-byte 8))
  (line-length 70 :type fixnum)
  (labels nil :type list)               ; (INDEX . NAME) of each label
  (debug nil :type boolean)             ; trace the run, as --debug does
  (need-last-line-p nil :type boolean))

(defstruct (sed-vm-state (:conc-name vm-) (:copier nil))
  "Persistent execution state carried across non-separate input files or streaming chunks."
  (line-no 0 :type fixnum)
  (hold-buf (make-array 256 :element-type '(unsigned-byte 8)) :type ub8-vector)
  (hold-len 0 :type fixnum)
  (in-range nil :type (or null simple-vector))
  (range-end-line nil :type (or null fixnum-vector))
  (write-files nil)
  (read-files nil)
  (exit-code 0 :type fixnum)
  (quit-p nil :type boolean)
  ;; A cycle that n or N could not finish, because the file ended and more
  ;; input follows: the index of that command, the pattern space, the
  ;; branch flag and the lines queued for the end of the cycle.
  (resume-pc nil :type (or null fixnum))
  (resume-pat nil :type (or null ub8-vector))
  (resume-flag nil)
  (resume-queue nil))

(defun close-vm-state-files (state)
  "Flush and close any open r/R/w/W file streams held in STATE."
  ;; Stream hash-table cleanup.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when state
    (when (vm-write-files state)
      (maphash (lambda (k stream)
                 (declare (ignore k))
                 (ignore-errors (force-output stream) (close stream)))
               (vm-write-files state))
      (clrhash (vm-write-files state)))
    (when (vm-read-files state)
      (maphash (lambda (k stream)
                 (declare (ignore k))
                 (when stream (ignore-errors (close stream))))
               (vm-read-files state))
      (clrhash (vm-read-files state)))))

(defun clone-sed-program (program)
  "Return PROGRAM (immutable across worker threads)."
  (declare (type sed-program program))
  program)

;;; Script text loading & reader

(defun %read-script-file (path &optional (utf8 t))
  "Read a -f script file PATH (or \"-\" for stdin) into a Lisp string."
  ;; File paths and streams are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (labels ((slurp (stream)
             (with-output-to-string (out)
               (loop for line = (read-line stream nil nil)
                     while line
                     do (write-string line out)
                        (write-char #\Newline out))))
           (read-as (fmt)
             (with-open-file (in path :direction :input :external-format fmt)
               (slurp in))))
    (if (string= path "-")
        (slurp *standard-input*)
        (handler-case
            (if utf8
                (handler-case (read-as :utf-8)
                  (error () (read-as '(:latin-1 :replacement #\?))))
                (read-as '(:latin-1 :replacement #\?)))
          (error (e)
            (error 'sed-script-error
                   :message (format nil "couldn't open file ~a: ~a" path e)))))))

(defun combine-script-sources (sources &optional (utf8 t))
  "Combine ordered (:expr . str) / (:file . path) SOURCES into one string.
The second value lists (START KIND LABEL TEXT) for each source, where LABEL is
the expression number or the file name, to say where an error happened."
  ;; Joins arbitrary script fragments.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((segments nil)
        (exprs 0)
        (offset 0))
    (values
     (with-output-to-string (out)
       (loop for (kind . val) in sources
             for text = (ecase kind
                          (:expr val)
                          (:file (%read-script-file val utf8)))
             do (push (list offset kind
                            (if (eq kind :expr) (incf exprs) val)
                            text)
                      segments)
                (write-string text out)
                (incf offset (length text))
                (when (and (plusp (length text))
                           (char/= (char text (1- (length text))) #\Newline))
                  (write-char #\Newline out)
                  (incf offset))))
     (nreverse segments))))

(defun %regexp-message (message)
  "MESSAGE of a regexp error, in GNU sed's words."
  ;; Error path only; speed does not matter.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (string= message "Unmatched { or \\{")
      "Unmatched \\{"
      message))

(defun script-location (segments pos)
  "GNU sed's words for where in the script index POS is, given SEGMENTS."
  ;; Error path only; speed does not matter.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((seg (or (find-if (lambda (s) (<= (first s) pos)) segments
                          :from-end t)
                 (list 0 :expr 1 ""))))
    (destructuring-bind (start kind label text) seg
      (let ((in (min (- pos start) (length text))))
        (if (eq kind :expr)
            (format nil "-e expression #~d, char ~d" label (max in 0))
            (format nil "file ~a line ~d" label
                    (1+ (count #\Newline text :end in))))))))

;;; Script parser

(defstruct (script-reader (:conc-name sr-) (:copier nil))
  (text "" :type simple-string)
  (pos 0 :type fixnum)
  (len 0 :type fixnum)
  (dialect :bre :type (member :bre :ere))
  (posix nil :type boolean)
  (utf8 t :type boolean)
  (sandbox nil :type boolean)
  (line-delim 10 :type (unsigned-byte 8))
  (last-regex nil)
  (need-last-line-p nil :type boolean))

(defun sr-peek (sr)
  (when (< (sr-pos sr) (sr-len sr))
    (char (sr-text sr) (sr-pos sr))))

(defun sr-next (sr)
  (when (< (sr-pos sr) (sr-len sr))
    (prog1 (char (sr-text sr) (sr-pos sr))
      (incf (sr-pos sr)))))

(defun sr-skip-hspaces (sr)
  (loop for ch = (sr-peek sr)
        while (and ch (member ch '(#\Space #\Tab)))
        do (incf (sr-pos sr))))

(defun sr-skip-ws-and-semis (sr)
  (loop
    (let ((ch (sr-peek sr)))
      (cond
        ((null ch) (return))
        ((member ch '(#\Space #\Tab #\Newline #\;))
         (incf (sr-pos sr)))
        ((char= ch #\#)
         (loop for c = (sr-next sr)
               while (and c (char/= c #\Newline))))
        (t (return))))))

(declaim (ftype (function (t) (values (or null fixnum) &optional))
                sr-read-uint))
(defun sr-read-uint (sr)
  (let ((start (sr-pos sr)))
    (loop for ch = (sr-peek sr)
          while (and ch (char<= #\0 ch #\9))
          do (incf (sr-pos sr)))
    (when (> (sr-pos sr) start)
      (values (the fixnum
                   (parse-integer (sr-text sr)
                                  :start start :end (sr-pos sr)))))))

(defun sr-read-delimited (sr delim &key (translate-n t) (brackets t)
                                        (keep-escapes t)
                                        (what "'s' command"))
  "Read characters up to unescaped DELIM; returns the extracted string.
When BRACKETS is true (regexes), handles `[...]', `[]...]', `[^]...]', and
POSIX sub-brackets `[:...:]', `[....]', `[=...=]'.  When KEEP-ESCAPES is NIL
(for `y///'), `\\\\' collapses to `\\' and `\\x' emits `x'."
  ;; Builds pattern/replacement strings dynamically.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((out (make-array 32 :element-type 'character :adjustable t :fill-pointer 0))
        (bracket-state nil)             ; nil, :after-open, :after-neg, :in
        (bracket-sub nil))              ; nil or #\:, #\., #\=
    (loop
      (let ((ch (sr-next sr)))
        (unless ch
          (error 'sed-script-error
                 :message (format nil "unterminated ~a" what)))
        (cond
          ((and (null bracket-state) (char= ch delim))
           (return (coerce out 'simple-string)))
          ((char= ch #\\)
           (let ((next (sr-next sr)))
             (unless next
               (error 'sed-script-error :message "unterminated `\\'"))
             (cond
               ((and (null bracket-state) (char= next delim))
                (vector-push-extend delim out))
               ((and translate-n (char= next #\n))
                (vector-push-extend #\Newline out))
               ((char= next #\\)
                (vector-push-extend #\\ out)
                (when keep-escapes
                  (vector-push-extend #\\ out)))
               ((and brackets (null bracket-state)
                     (member next '(#\x #\o #\d #\c))
                     (numeric-escape (sr-text sr) (1- (sr-pos sr))))
                (multiple-value-bind (code end)
                    (numeric-escape (sr-text sr) (1- (sr-pos sr)))
                  ;; GNU sed hands the decoded character to the regexp as is.
                  (vector-push-extend (code-char code) out)
                  (setf (sr-pos sr) end)))
               (t
                (when keep-escapes
                  (vector-push-extend #\\ out))
                (vector-push-extend next out)))
             (when (member bracket-state '(:after-open :after-neg))
               (setf bracket-state :in))))
          ((and brackets bracket-state)
           (cond
             (bracket-sub
              (vector-push-extend ch out)
              (when (and (char= ch bracket-sub) (eql (sr-peek sr) #\]))
                (vector-push-extend (sr-next sr) out)
                (setf bracket-sub nil))
              (setf bracket-state :in))
             ((and (eq bracket-state :after-open) (char= ch #\^))
              (vector-push-extend ch out)
              (setf bracket-state :after-neg))
             ((and (member bracket-state '(:after-open :after-neg)) (char= ch #\]))
              (vector-push-extend ch out)
              (setf bracket-state :in))
             ((and (char= ch #\[) (member (sr-peek sr) '(#\: #\. #\=)))
              (setf bracket-sub (sr-next sr)
                    bracket-state :in)
              (vector-push-extend #\[ out)
              (vector-push-extend bracket-sub out))
             ((char= ch #\])
              (vector-push-extend ch out)
              (setf bracket-state nil))
             (t
              (vector-push-extend ch out)
              (setf bracket-state :in))))
          ((and brackets (char= ch #\[))
           (setf bracket-state :after-open
                 bracket-sub nil)
           (vector-push-extend ch out))
          (t
           (vector-push-extend ch out)))))))

(defun sr-read-regex-addr (sr delim)
  (let ((pat (sr-read-delimited sr delim :what "address regex"))
        (case-fold nil)
        (multiline nil))
    (loop for ch = (sr-peek sr)
          while (and ch (member ch '(#\I #\M)))
          do (incf (sr-pos sr))
             (unless (sr-posix sr)
               (when (char= ch #\I) (setf case-fold t))
               (when (char= ch #\M) (setf multiline t))))
    (let ((re (if (zerop (length pat))
                  (or (sr-last-regex sr)
                      (error 'sed-script-error :message "no previous regular expression"))
                  (cached-compile-regexp pat :dialect (sr-dialect sr)
                                             :case-fold case-fold
                                             :posix (sr-posix sr)
                                             :utf8 (sr-utf8 sr)
                                             :line-delim (sr-line-delim sr)
                                             :multiline multiline))))
      (setf (sr-last-regex sr) re)
      (make-sed-addr :kind :regex :regexp re))))

(defun sr-read-address (sr)
  (sr-skip-hspaces sr)
  (let ((ch (sr-peek sr)))
    (cond
      ((null ch) nil)
      ((char<= #\0 ch #\9)
       (let ((n1 (sr-read-uint sr)))
         (if (and (not (sr-posix sr)) (eql (sr-peek sr) #\~))
             (progn
               (incf (sr-pos sr))
               (let ((step (or (sr-read-uint sr) 0)))
                 (make-sed-addr :kind :step :n1 n1 :n2 step)))
             (make-sed-addr :kind :line :n1 n1))))
      ((char= ch #\$)
       (incf (sr-pos sr))
       (setf (sr-need-last-line-p sr) t)
       (make-sed-addr :kind :last))
      ((char= ch #\/)
       (incf (sr-pos sr))
       (sr-read-regex-addr sr #\/))
      ((char= ch #\\)
       (incf (sr-pos sr))
       (let ((delim (or (sr-next sr)
                        (error 'sed-script-error :message "unexpected end of script"))))
         (sr-read-regex-addr sr delim)))
      (t nil))))

(defun sr-read-addr2 (sr)
  (sr-skip-hspaces sr)
  (let ((ch (sr-peek sr)))
    (cond
      ((and (not (sr-posix sr)) (eql ch #\+))
       (incf (sr-pos sr))
       (let ((n (or (sr-read-uint sr) 0)))
         (make-sed-addr :kind :rel-offset :n1 n)))
      ((and (not (sr-posix sr)) (eql ch #\~))
       (incf (sr-pos sr))
       (let ((n (or (sr-read-uint sr) 1)))
         (make-sed-addr :kind :rel-step :n1 (max 1 n))))
      (t
       (sr-read-address sr)))))

(defun sr-end-of-command (sr)
  "Signal an error unless the command just read is properly ended."
  (sr-skip-hspaces sr)
  (let ((ch (sr-peek sr)))
    (when (and ch (not (member ch '(#\Newline #\; #\} #\#))))
      (incf (sr-pos sr))
      (error 'sed-script-error :message "extra characters after command"))))

(defun %check-references (replacement groups)
  "Signal an error if REPLACEMENT refers to a group above GROUPS."
  ;; The script text is any string; this runs once per s command.
  (declare (type string replacement)
           (type fixnum groups)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with i of-type fixnum = 0
        with len = (length replacement)
        while (< i len)
        do (if (char= (char replacement i) #\\)
               (let ((next (when (< (1+ i) len) (char replacement (1+ i)))))
                 (when (and next (char<= #\1 next #\9)
                            (> (digit-char-p next) groups))
                   (error 'sed-script-error
                          :message (format nil "invalid reference \\~c on 's' command's RHS" next)))
                 (incf i 2))
               (incf i))))

(defun sr-read-subst-cmd (sr addr1 addr2 negated quiet-p)
  (let ((delim (or (sr-next sr)
                   (error 'sed-script-error :message "unterminated 's' command"))))
    (when (member delim '(#\Newline #\\))
      (error 'sed-script-error :message "delimiter cannot be newline or backslash"))
    (let* ((pat (sr-read-delimited sr delim))
           (rep (sr-read-delimited sr delim :translate-n nil :brackets nil))
           (global-p nil)
           (print-p nil)
           (case-fold nil)
           (multiline nil)
           (exec-p nil)
           (nth 1)
           (number-p nil)
           (write-file nil))
      (loop
        (let ((ch (sr-peek sr)))
          (cond
            ((null ch) (return))
            ((member ch '(#\Space #\Tab)) (incf (sr-pos sr)))
            ((member ch '(#\Newline #\; #\} #\#)) (return))
            ((char= ch #\g)
             (when global-p
               (incf (sr-pos sr))
               (error 'sed-script-error
                      :message "multiple 'g' options to 's' command"))
             (setf global-p t) (incf (sr-pos sr)))
            ((char= ch #\p)
             (when print-p
               (incf (sr-pos sr))
               (error 'sed-script-error
                      :message "multiple 'p' options to 's' command"))
             (setf print-p t) (incf (sr-pos sr)))
            ((and (member ch '(#\i #\I)) (not (sr-posix sr)))
             (setf case-fold t) (incf (sr-pos sr)))
            ((and (member ch '(#\m #\M)) (not (sr-posix sr)))
             (setf multiline t) (incf (sr-pos sr)))
            ((and (char= ch #\e) (not (sr-posix sr)))
             (when (sr-sandbox sr)
               (error 'sed-script-error :message "e/r/w commands disabled in sandbox mode"))
             (setf exec-p t) (incf (sr-pos sr)))
            ((char<= #\0 ch #\9)
             (when number-p
               (incf (sr-pos sr))
               (error 'sed-script-error
                      :message "multiple number options to 's' command"))
             (setf nth (sr-read-uint sr)
                   number-p t)
             (when (zerop nth)
               (error 'sed-script-error
                      :message "number option to 's' command may not be zero")))
            ((char= ch #\w)
             (when (sr-sandbox sr)
               (error 'sed-script-error :message "e/r/w commands disabled in sandbox mode"))
             (incf (sr-pos sr))
             (sr-skip-hspaces sr)
             (let ((start (sr-pos sr)))
               (loop for c = (sr-peek sr)
                     while (and c (char/= c #\Newline))
                     do (incf (sr-pos sr)))
               (setf write-file (string-right-trim '(#\Space #\Tab)
                                                   (subseq (sr-text sr) start (sr-pos sr))))
               (when (zerop (length write-file))
                 (error 'sed-script-error
                        :message "missing filename in r/R/w/W commands")))
             (return))
            (t
             (incf (sr-pos sr))
             (error 'sed-script-error
                    :message "unknown option to 's'")))))
      (let ((re (if (zerop (length pat))
                    (or (sr-last-regex sr)
                        (error 'sed-script-error :message "no previous regular expression"))
                    (cached-compile-regexp pat :dialect (sr-dialect sr)
                                               :case-fold case-fold
                                               :posix (sr-posix sr)
                                               :utf8 (sr-utf8 sr)
                                               :line-delim (sr-line-delim sr)
                                               :multiline multiline))))
        (setf (sr-last-regex sr) re)
        (%check-references rep (re-group-count re))
        (let ((spec (build-subst-spec re rep
                                      :global-p global-p
                                      :quiet-p quiet-p
                                      :print-p print-p
                                      :nth nth
                                      :line-delim (sr-line-delim sr)
                                      :utf8 (sr-utf8 sr)
                                      :posix (sr-posix sr)
                                      :write-file write-file
                                      :exec-p exec-p)))
          (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated
                        :op #\s :arg spec))))))

(defun %build-y-spec (src dst)
  (declare (type string src dst)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((table (make-hash-table :test 'eql))
        (lut (make-array 256 :element-type '(unsigned-byte 8)))
        (seen (make-array 256 :element-type 'bit :initial-element 0))
        (byte-only t))
    (dotimes (i 256)
      (setf (aref lut i) i))
    (loop for i below (length src)
          for sc of-type fixnum = (char-code (char src i))
          for dc of-type fixnum = (char-code (char dst i))
          do (when (or (>= sc 128) (>= dc 128))
               (setf byte-only nil))
             (unless (gethash sc table)
               (setf (gethash sc table) dc))
             (when (and (< sc 256) (zerop (sbit seen sc)))
               (setf (sbit seen sc) 1
                     (aref lut sc) (logand dc #xff))))
    ;; Detect single contiguous shifted range (e.g. a..z -> A..Z) for SIMD fast path.
    (let ((lo 256)
          (hi -1)
          (delta 0)
          (contig t))
      (dotimes (b 256)
        (when (/= (aref lut b) b)
          (let ((d (- (aref lut b) b)))
            (cond
              ((> lo hi)
               (setf lo b hi b delta d))
              ((and (= b (1+ hi)) (= d delta))
               (setf hi b))
              (t
               (setf contig nil)
               (return))))))
      (when (or (not byte-only) (> lo hi))
        (setf contig nil))
      (make-y-spec :byte-only-p byte-only
                   :lut lut
                   :map-table table
                   :range-lo (if contig lo 0)
                   :range-hi (if contig hi 0)
                   :range-delta (if contig delta 0)
                   :contiguous-p contig))))

(defun sr-read-y-cmd (sr addr1 addr2 negated)
  (let ((delim (or (sr-next sr)
                   (error 'sed-script-error :message "unterminated 'y' command"))))
    (let* ((src (sr-read-delimited sr delim :brackets nil :keep-escapes nil
                                            :what "'y' command"))
           (dst (sr-read-delimited sr delim :brackets nil :keep-escapes nil
                                            :what "'y' command")))
      (unless (= (length src) (length dst))
        (error 'sed-script-error :message "'y' command strings have different lengths"))
      (sr-end-of-command sr)
      (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated
                    :op #\y :arg (%build-y-spec src dst)))))

(defun sr-read-text-arg (sr)
  "Read text argument for a/i/c (optional leading backslash + newline, multiline via \\)."
  ;; Builds text buffer dynamically.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sr-skip-hspaces sr)
  (when (member (sr-peek sr) '(nil #\Newline))
    (error 'sed-script-error
           :message "expected \\ after 'a', 'c' or 'i'"))
  (when (eql (sr-peek sr) #\\)
    (incf (sr-pos sr))
    (when (eql (sr-peek sr) #\Newline)
      (incf (sr-pos sr))))
  (let ((out (make-array 32 :element-type 'character :adjustable t :fill-pointer 0)))
    (loop
      (let ((ch (sr-next sr)))
        (unless ch (return))
        (cond
          ((char= ch #\Newline) (return))
          ((char= ch #\\)
           (let ((next (sr-next sr)))
             (cond ((null next) (return))
                   ((char= next #\Newline) (vector-push-extend #\Newline out))
                   (t (vector-push-extend next out)))))
          (t (vector-push-extend ch out)))))
    (codes-to-utf8-vector (map 'list #'char-code out) (sr-utf8 sr))))

(defun sr-read-label-arg (sr)
  (sr-skip-hspaces sr)
  (let ((start (sr-pos sr)))
    (loop for ch = (sr-peek sr)
          while (and ch (not (member ch '(#\Space #\Tab #\Newline #\; #\} #\#))))
          do (incf (sr-pos sr)))
    (subseq (sr-text sr) start (sr-pos sr))))

(defun %analyze-fast-program (cmds quiet-p utf8)
  "Classify CMDS into (VALUES FAST-SUBST FAST-KIND FAST-DATA)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; 2-command quiet: `-n '1p;$p'`
  (when (and quiet-p (= (length cmds) 2))
    (let* ((c0 (svref cmds 0))
           (c1 (svref cmds 1))
           (a0 (sed-cmd-addr1 c0))
           (a1 (sed-cmd-addr1 c1)))
      (when (and (char= (sed-cmd-op c0) #\p) (char= (sed-cmd-op c1) #\p)
                 (not (sed-cmd-negated c0)) (not (sed-cmd-negated c1))
                 (null (sed-cmd-addr2 c0)) (null (sed-cmd-addr2 c1))
                 a0 (eq (sed-addr-kind a0) :line) (= (sed-addr-n1 a0) 1)
                 a1 (eq (sed-addr-kind a1) :last))
        (return-from %analyze-fast-program (values nil :head-tail t)))))
  ;; 2-command non-quiet trim: `1d;$d`, `1,Nd;$d`, `$d;1d`, `$d;1,Nd`
  (when (and (not quiet-p) (= (length cmds) 2))
    (flet ((head-del-n (cmd)
             (let ((a1 (sed-cmd-addr1 cmd))
                   (a2 (sed-cmd-addr2 cmd)))
               (when (and (char= (sed-cmd-op cmd) #\d)
                          (not (sed-cmd-negated cmd))
                          a1 (eq (sed-addr-kind a1) :line) (= (sed-addr-n1 a1) 1)
                          (or (null a2) (eq (sed-addr-kind a2) :line)))
                 (if a2 (max 1 (sed-addr-n1 a2)) 1))))
           (tail-del-p (cmd)
             (let ((a1 (sed-cmd-addr1 cmd)))
               (and (char= (sed-cmd-op cmd) #\d)
                    (not (sed-cmd-negated cmd))
                    (null (sed-cmd-addr2 cmd))
                    a1 (eq (sed-addr-kind a1) :last)))))
      (let* ((c0 (svref cmds 0))
             (c1 (svref cmds 1))
             (h0 (head-del-n c0))
             (h1 (head-del-n c1)))
        (cond
          ((and h0 (tail-del-p c1))
           (return-from %analyze-fast-program (values nil :trim-lines (cons h0 t))))
          ((and h1 (tail-del-p c0))
           (return-from %analyze-fast-program (values nil :trim-lines (cons h1 t))))))))
  (unless (= (length cmds) 1)
    (return-from %analyze-fast-program (values nil nil nil)))
  (let* ((cmd (aref cmds 0))
         (op (sed-cmd-op cmd))
         (a1 (sed-cmd-addr1 cmd))
         (a2 (sed-cmd-addr2 cmd))
         (neg (sed-cmd-negated cmd)))
    (cond
      ;; Unaddressed s/// -> :subst or :subst-write
      ((and (char= op #\s) (null a1) (null a2) (not neg))
       (let ((spec (the subst-spec (sed-cmd-arg cmd)))
             (wpath (sspec-write-file (the subst-spec (sed-cmd-arg cmd)))))
         (cond
           ((and (= (sspec-nth spec) 1)
                 (null wpath)
                 (not (sspec-exec-p spec))
                 (if quiet-p (sspec-print-p spec) (not (sspec-print-p spec))))
            (values spec :subst spec))
           ((and (= (sspec-nth spec) 1)
                 wpath (plusp (length (the string wpath)))
                 (not (sspec-exec-p spec))
                 (or quiet-p (not (sspec-print-p spec))))
            (values nil :subst-write spec))
           (t
            (values nil nil nil)))))
      ;; /RE/w file or /RE/!w file -> :filter-write
      ((and (char= op #\w) a1 (null a2) (eq (sed-addr-kind a1) :regex)
            (plusp (length (the string (sed-cmd-arg cmd)))))
       (values nil :filter-write (list (sed-addr-regexp a1) neg (sed-cmd-arg cmd))))
      ;; /RE1/,/RE2/s/// -> :regex-range-subst
      ((and (char= op #\s) a1 a2
            (eq (sed-addr-kind a1) :regex) (eq (sed-addr-kind a2) :regex))
       (let ((spec (the subst-spec (sed-cmd-arg cmd))))
         (if (and (= (sspec-nth spec) 1)
                  (null (sspec-write-file spec))
                  (not (sspec-exec-p spec))
                  (if quiet-p (sspec-print-p spec) (not (sspec-print-p spec))))
             (values nil :regex-range-subst
                     (list (sed-addr-regexp a1) (sed-addr-regexp a2) neg spec))
             (values nil nil nil))))
      ;; /RE1/,/RE2/d or -n '/RE1/,/RE2/p' -> :regex-range-filter
      ((and a1 a2 (eq (sed-addr-kind a1) :regex) (eq (sed-addr-kind a2) :regex)
            (or (and (char= op #\d) (not quiet-p))
                (and (char= op #\p) quiet-p)))
       (let ((keep-active (if (char= op #\d) neg (not neg))))
         (values nil :regex-range-filter
                 (list (sed-addr-regexp a1) (sed-addr-regexp a2) keep-active))))
      ;; `$!s///` -> parallel subst on [0..last-line-start) + copy last line
      ((and (not quiet-p) (char= op #\s) neg a1 (eq (sed-addr-kind a1) :last) (null a2))
       (let ((spec (the subst-spec (sed-cmd-arg cmd))))
         (if (and (= (sspec-nth spec) 1)
                  (not (sspec-print-p spec))
                  (null (sspec-write-file spec))
                  (not (sspec-exec-p spec)))
             (values nil :not-last-subst spec)
             (values nil nil nil))))
      ;; N,Ms/// or Ns/// -> :range-subst
      ((and (char= op #\s) a1 (eq (sed-addr-kind a1) :line)
            (>= (sed-addr-n1 a1) 1)
            (or (null a2) (and (eq (sed-addr-kind a2) :line) (>= (sed-addr-n1 a2) 1)))
            (not neg))
       (let ((spec (the subst-spec (sed-cmd-arg cmd)))
             (n1 (sed-addr-n1 a1))
             (n2 (if a2 (max (sed-addr-n1 a1) (sed-addr-n1 a2)) (sed-addr-n1 a1))))
         (if (and (= (sspec-nth spec) 1)
                  (null (sspec-write-file spec))
                  (not (sspec-exec-p spec))
                  (if quiet-p (sspec-print-p spec) (not (sspec-print-p spec))))
             (values nil :range-subst (list :start-line n1 :end-line n2 :spec spec))
             (values nil nil nil))))
      ;; /pat/d (quiet-p nil) or -n '/pat/p' (quiet-p t) -> :filter
      ((and (null a2) a1 (eq (sed-addr-kind a1) :regex)
            (or (and (char= op #\d) (not quiet-p))
                (and (char= op #\p) quiet-p)))
       (let ((keep-matching (if (char= op #\d) neg (not neg))))
         (values nil :filter (list :regexp (sed-addr-regexp a1)
                                   :keep-matching-p keep-matching))))
      ;; Unaddressed byte/ASCII y/// -> :translit
      ((and (char= op #\y) (null a1) (null a2) (not neg) (not quiet-p))
       (let ((yspec (the y-spec (sed-cmd-arg cmd))))
         (if (or (yspec-byte-only-p yspec) (not utf8))
             (values nil :translit yspec)
             (values nil nil nil))))
      ;; -n '1,Np' / -n 'N,Mp' / -n 'Np' -> :head
      ((and quiet-p (char= op #\p) (not neg) a1
            (eq (sed-addr-kind a1) :line) (>= (sed-addr-n1 a1) 1)
            (or (null a2) (and (eq (sed-addr-kind a2) :line) (>= (sed-addr-n1 a2) 1))))
       (let ((n1 (sed-addr-n1 a1))
             (n2 (if a2 (max (sed-addr-n1 a1) (sed-addr-n1 a2)) (sed-addr-n1 a1))))
         (values nil :head (cons n1 n2))))
      ;; -n '$p' or '$!d' -> :tail
      ((and a1 (null a2) (eq (sed-addr-kind a1) :last)
            (or (and quiet-p (char= op #\p) (not neg))
                (and (not quiet-p) (char= op #\d) neg)))
       (values nil :tail t))
      ;; `1d` / `1,Nd` -> :trim-lines
      ((and (not quiet-p) (char= op #\d) (not neg) a1
            (eq (sed-addr-kind a1) :line) (= (sed-addr-n1 a1) 1)
            (or (null a2) (eq (sed-addr-kind a2) :line)))
       (values nil :trim-lines (cons (if a2 (max 1 (sed-addr-n1 a2)) 1) nil)))
      ;; `$d` -> :trim-lines
      ((and (not quiet-p) (char= op #\d) (not neg) a1 (null a2)
            (eq (sed-addr-kind a1) :last))
       (values nil :trim-lines (cons 0 t)))
      ;; `Nq` / `NQ` -> :quit-line
      ((and (member op '(#\q #\Q)) (not neg) a1 (null a2)
            (eq (sed-addr-kind a1) :line) (plusp (sed-addr-n1 a1)))
       (values nil :quit-line
               (list (if (char= op #\Q) (1- (sed-addr-n1 a1)) (sed-addr-n1 a1))
                     (char= op #\Q)
                     (sed-cmd-exit-code cmd))))
      ;; `/re/q` / `/re/Q` -> :quit-regex
      ((and (member op '(#\q #\Q)) (not neg) a1 (null a2)
            (eq (sed-addr-kind a1) :regex))
       (values nil :quit-regex
               (list (sed-addr-regexp a1) (char= op #\Q) (sed-cmd-exit-code cmd))))
      ;; `-n start~step p` -> :step-print
      ((and quiet-p (char= op #\p) (not neg) a1 (null a2)
            (eq (sed-addr-kind a1) :step) (plusp (sed-addr-n2 a1)))
       (values nil :step-print (cons (sed-addr-n1 a1) (sed-addr-n2 a1))))
      ;; `start~step F` -> :step-filename
      ((and (char= op #\F) (not neg) a1 (null a2)
            (eq (sed-addr-kind a1) :step) (plusp (sed-addr-n2 a1)))
       (values nil :step-filename (cons (sed-addr-n1 a1) (sed-addr-n2 a1))))
      (t
       (values nil nil nil)))))

(defun sr-read-e-arg (sr)
  "Read optional shell command argument for `e'. Returns NIL for 0-arg `e',
or a UB8-VECTOR for `e command'."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sr-skip-hspaces sr)
  (let ((ch (sr-peek sr)))
    (when (or (null ch) (member ch '(#\Newline #\; #\})))
      (return-from sr-read-e-arg nil)))
  (let ((out (make-array 32 :element-type 'character :adjustable t :fill-pointer 0)))
    (loop
      (let ((ch (sr-next sr)))
        (unless ch (return))
        (cond
          ((char= ch #\Newline) (return))
          ((char= ch #\\)
           (let ((next (sr-next sr)))
             (cond ((null next) (vector-push-extend #\\ out) (return))
                   ((char= next #\Newline) (vector-push-extend #\Newline out))
                   (t (vector-push-extend #\\ out)
                      (vector-push-extend next out)))))
          (t (vector-push-extend ch out)))))
    (codes-to-utf8-vector (map 'list #'char-code out) (sr-utf8 sr))))

(defun compile-sed-program (sources &key (dialect :bre) posix quiet
                                         (line-length 70) (utf8 t)
                                         sandbox (line-delim 10))
  "Compile SOURCES (string or list of (:expr . str) / (:file . path)) into a SED-PROGRAM."
  ;; Script parser manipulates dynamic AST/command vectors.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (text segments)
      (if (stringp sources)
          (values sources nil)
          (combine-script-sources sources utf8))
   (let* ((auto-quiet (or quiet
                         (and (>= (length text) 2)
                              (char= (char text 0) #\#)
                              (char= (char text 1) #\n))))
         (sr (make-script-reader :text (coerce text 'simple-string)
                                 :len (length text)
                                 :dialect dialect :posix posix :utf8 utf8
                                 :sandbox sandbox :line-delim line-delim))
         (cmds (make-array 16 :adjustable t :fill-pointer 0))
         (labels (make-hash-table :test 'equal))
         (blocks nil))
    (handler-bind
        ((sed-script-error
           (lambda (e)
             (unless (sed-script-error-location e)
               (setf (sed-script-error-location e)
                     (script-location
                      segments
                      (if (string= (sed-script-error-message e)
                                   "no previous regular expression")
                          0
                          (sr-pos sr)))))))
         (invalid-regexp
           (lambda (e)
             (error 'sed-script-error
                    :message (%regexp-message (invalid-regexp-message e))
                    :location (script-location segments (sr-pos sr))))))
     (loop
      (sr-skip-ws-and-semis sr)
      (when (>= (sr-pos sr) (sr-len sr))
        (return))
      (let ((addr1 (sr-read-address sr))
            (addr2 nil)
            (negated nil))
        (sr-skip-hspaces sr)
        (when (and addr1 (eql (sr-peek sr) #\,))
          (incf (sr-pos sr))
          (setf addr2 (or (sr-read-addr2 sr)
                          (progn
                            (incf (sr-pos sr))
                            (error 'sed-script-error
                                   :message "unexpected ','")))))
        (when (and addr1 (eq (sed-addr-kind addr1) :line) (zerop (sed-addr-n1 addr1)))
          (when (or posix (null addr2) (not (eq (sed-addr-kind addr2) :regex)))
            (incf (sr-pos sr))
            (error 'sed-script-error :message "invalid usage of line address 0")))
        (sr-skip-hspaces sr)
        (loop while (eql (sr-peek sr) #\!)
              do (when negated
                   (incf (sr-pos sr))
                   (error 'sed-script-error :message "multiple '!'s"))
                 (setf negated t)
                 (incf (sr-pos sr))
                 (sr-skip-hspaces sr))
        (let ((op (or (sr-next sr)
                      (error 'sed-script-error :message "missing command"))))
          (case op
            (#\{
             (let ((idx (vector-push-extend
                         (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated
                                       :op #\{ :arg 0)
                         cmds)))
               (push idx blocks)))
            (#\}
             (unless blocks
               (error 'sed-script-error :message "unexpected '}'"))
             (sr-end-of-command sr)
             (let ((open-idx (pop blocks)))
               (setf (sed-cmd-arg (aref cmds open-idx)) (fill-pointer cmds))))
            (#\:
             (let ((name (sr-read-label-arg sr)))
               (when (zerop (length name))
                 (error 'sed-script-error :message "\":\" lacks a label"))
               (setf (gethash name labels) (fill-pointer cmds))))
            ((#\b #\t #\T)
             (when (and posix (char= op #\T))
               (error 'sed-script-error :message "`T' is a GNU extension"))
             (let ((name (sr-read-label-arg sr)))
               (vector-push-extend
                (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated
                              :op op :arg name :label name)
                cmds)))
            (#\s
             (vector-push-extend
              (sr-read-subst-cmd sr addr1 addr2 negated auto-quiet)
              cmds))
            (#\y
             (vector-push-extend
              (sr-read-y-cmd sr addr1 addr2 negated)
              cmds))
            ((#\d #\D #\p #\P #\= #\n #\N #\h #\H #\g #\G #\x #\z)
             (when (and posix (char= op #\z))
               (error 'sed-script-error :message "`z' is a GNU extension"))
             (sr-end-of-command sr)
             (vector-push-extend
              (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated :op op)
              cmds))
            ((#\q #\Q)
             (when (and posix (char= op #\Q))
               (error 'sed-script-error :message "`Q' is a GNU extension"))
             (sr-skip-hspaces sr)
             (let ((code (or (sr-read-uint sr) 0)))
               (when (and posix (plusp code))
                 (error 'sed-script-error :message "exit code on `q' is a GNU extension"))
               (sr-end-of-command sr)
               (vector-push-extend
                (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated
                              :op op :exit-code code)
                cmds)))
            ((#\a #\i #\c)
             (let ((txt (sr-read-text-arg sr)))
               (vector-push-extend
                (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated
                              :op op :arg txt)
                cmds)))
            ((#\r #\R #\w #\W)
             (when sandbox
               (error 'sed-script-error :message "e/r/w commands disabled in sandbox mode"))
             (when (and posix (member op '(#\R #\W)))
               (error 'sed-script-error :message "R/W commands are GNU extensions"))
             (sr-skip-hspaces sr)
             (let ((start (sr-pos sr)))
               (loop for c = (sr-peek sr)
                     while (and c (char/= c #\Newline))
                     do (incf (sr-pos sr)))
               (let ((fname (string-right-trim '(#\Space #\Tab)
                                               (subseq (sr-text sr) start (sr-pos sr)))))
                 (when (zerop (length fname))
                   (error 'sed-script-error
                          :message "missing filename in r/R/w/W commands"))
                 (vector-push-extend
                  (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated
                                :op op :arg fname)
                  cmds))))
            (#\l
             (sr-skip-hspaces sr)
             (let ((w (or (sr-read-uint sr) line-length)))
               (sr-end-of-command sr)
               (vector-push-extend
                (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated
                              :op op :exit-code w)
                cmds)))
            (#\e
             (when posix
               (error 'sed-script-error :message "`e' is a GNU extension"))
             (when sandbox
               (error 'sed-script-error :message "e/r/w commands disabled in sandbox mode"))
             (vector-push-extend
              (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated
                            :op #\e :arg (sr-read-e-arg sr))
              cmds))
            (#\F
             (when posix
               (error 'sed-script-error :message "`F' is a GNU extension"))
             (sr-end-of-command sr)
             (vector-push-extend
              (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated :op #\F)
              cmds))
            (#\v
             (when posix
               (error 'sed-script-error :message "`v' is a GNU extension"))
             (when (or addr1 addr2 negated)
               (error 'sed-script-error :message "`v' does not accept addresses"))
             (sr-skip-hspaces sr)
             (let ((start (sr-pos sr)))
               (loop for c = (sr-peek sr)
                     while (and c (not (member c '(#\Newline #\; #\} #\#))))
                     do (incf (sr-pos sr)))
               (let ((req (%parse-version-tuple (subseq (sr-text sr) start (sr-pos sr)))))
                 (when (%version-greater-p req *sed-compat-version*)
                   (error 'sed-script-error :message "expected newer version of sed")))))
            (t
             (error 'sed-script-error
                    :message (format nil "unknown command: '~c'" op)))))))
    )
    (when blocks
      (error 'sed-script-error :message "unmatched '{'"
                               :location "-e expression #1, char 0"))
    (let ((cmd-vec (coerce cmds 'simple-vector)))
      ;; Resolve branch label targets to instruction indices.
      (dotimes (i (length cmd-vec))
        (let ((cmd (svref cmd-vec i)))
          (when (member (sed-cmd-op cmd) '(#\b #\t #\T))
            (let ((name (sed-cmd-arg cmd)))
              (setf (sed-cmd-arg cmd)
                    (if (zerop (length (the string name)))
                        (length cmd-vec)
                        (or (gethash name labels)
                            (error 'sed-script-error
                                   :message (format nil "can't find label for jump to '~a'" name)
                                   :status +exit-fatal+))))))))
      (multiple-value-bind (fast-subst fast-kind fast-data)
          (%analyze-fast-program cmd-vec auto-quiet utf8)
        (make-sed-program
         :commands cmd-vec
         :fast-subst fast-subst
         :fast-kind fast-kind
         :fast-data fast-data
         :quiet-p (and auto-quiet t)
         :dialect dialect
         :posix (and posix t)
         :utf8 (and utf8 t)
         :line-delim line-delim
         :line-length line-length
         :labels (loop for name being the hash-keys of labels
                         using (hash-value index)
                       collect (cons index name))
         :need-last-line-p (sr-need-last-line-p sr)))))))

;;; General sed cycle interpreter (over SAP lines into out-slab)

(defun %addr-matches-p (addr line-no last-line-p pat-buf pat-len regs)
  (declare (type fixnum line-no pat-len)
           (type ub8-vector pat-buf)
           (type fixnum-vector regs))
  (ecase (sed-addr-kind addr)
    (:line (= line-no (sed-addr-n1 addr)))
    (:last last-line-p)
    (:step (let ((first (sed-addr-n1 addr))
                 (step (sed-addr-n2 addr)))
             (if (zerop step)
                 (= line-no first)
                 (and (>= line-no first)
                      (zerop (mod (- line-no first) step))))))
    (:regex
     (not (null (search-ub8 (sed-addr-regexp addr)
                            pat-buf 0 pat-len 0 pat-len pat-len regs))))))

(defun %cmd-active-p (cmd pc in-range-vec end-line-vec line-no last-line-p pat-buf pat-len regs)
  (declare (type sed-cmd cmd)
           (type fixnum pc line-no pat-len)
           (type simple-vector in-range-vec)
           (type fixnum-vector end-line-vec)
           (type ub8-vector pat-buf)
           (type fixnum-vector regs))
  (let ((a1 (sed-cmd-addr1 cmd))
        (a2 (sed-cmd-addr2 cmd)))
    (let ((raw
            (cond
              ((null a1) t)
              ((null a2) (%addr-matches-p a1 line-no last-line-p pat-buf pat-len regs))
              ((eq (svref in-range-vec pc) t)
               (let ((end-hit
                       (ecase (sed-addr-kind a2)
                         (:rel-offset (>= line-no (aref end-line-vec pc)))
                         (:rel-step (and (>= line-no (aref end-line-vec pc))
                                         (zerop (mod line-no (sed-addr-n1 a2)))))
                         ((:line :last :step :regex)
                          (or (%addr-matches-p a2 line-no last-line-p pat-buf pat-len regs)
                              (and (eq (sed-addr-kind a2) :line)
                                   (>= line-no (sed-addr-n1 a2))))))))
                 (when end-hit
                   (setf (svref in-range-vec pc)
                         (if (eq (sed-addr-kind a1) :line) :closed nil)))
                 ;; A line number end that n or N stepped over ends the
                 ;; range without this line being in it.
                 (not (and (eq (sed-addr-kind a2) :line)
                           (> line-no (sed-addr-n1 a2))))))
              (t
               ;; GNU sed: a range that starts at a line number also starts
               ;; later, when that line was read by n or N, but only once.
               (when (if (and (eq (sed-addr-kind a1) :line)
                              (plusp (sed-addr-n1 a1)))
                         (and (not (eq (svref in-range-vec pc) :closed))
                              (>= line-no (sed-addr-n1 a1)))
                         (%addr-matches-p a1 line-no last-line-p pat-buf pat-len regs))
                 (case (sed-addr-kind a2)
                   (:rel-offset
                    (setf (aref end-line-vec pc) (+ line-no (sed-addr-n1 a2)))
                    (when (plusp (sed-addr-n1 a2))
                      (setf (svref in-range-vec pc) t)))
                   (:rel-step
                    (setf (aref end-line-vec pc) (1+ line-no))
                    (when (or (< line-no (sed-addr-n1 a2))
                              (not (zerop (mod line-no (sed-addr-n1 a2)))))
                      (setf (svref in-range-vec pc) t)))
                   (t
                    (unless (and (eq (sed-addr-kind a2) :line)
                                 (<= (sed-addr-n1 a2) line-no))
                      (setf (svref in-range-vec pc) t))))
                 (when (and (eq (sed-addr-kind a1) :line)
                            (or (eq (sed-addr-kind a2) :line)
                                (and (eq (sed-addr-kind a2) :rel-offset)
                                     (zerop (sed-addr-n1 a2))))
                            (not (eq (svref in-range-vec pc) t)))
                   (setf (svref in-range-vec pc) :closed))
                 t)))))
      (if (sed-cmd-negated cmd) (not raw) raw))))

(defun %advance-empty-pos (sap pos pat-len utf8)
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum pos pat-len))
  (if (>= pos pat-len)
      (1+ pat-len)
      (if (and utf8 (>= (sb-sys:sap-ref-8 sap pos) 128))
          (nth-value 1 (utf8-decode-sap sap pos pat-len))
          (1+ pos))))

(defun %apply-subst-to-buf (spec pat-buf pat-len regs utf8
                           &optional work-slab first-regs)
  "Apply SUBST-SPEC to PAT-BUF[0..PAT-LEN); returns (VALUES NEW-BUF NEW-LEN MATCHED-P)."
  ;; Builds new pattern buffer on replacement.
  (declare (type subst-spec spec)
           (type ub8-vector pat-buf)
           (type fixnum pat-len)
           (type fixnum-vector regs)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((re (sspec-regexp spec))
        (global-p (sspec-global-p spec))
        (nth (sspec-nth spec))
        (out (if work-slab
                 (slab-reset work-slab)
                 (make-out-slab :buf (make-array (max 64 pat-len)
                                                 :element-type '(unsigned-byte 8)))))
        (pos 0)
        (cursor 0)
        (occ 0)
        (matched-p nil)
        (min-next-pos -1))
    (sb-sys:with-pinned-objects (pat-buf)
      (let ((sap (sb-sys:vector-sap pat-buf)))
        (loop while (<= pos pat-len)
              for hit = (search-sap re sap pos pat-len 0 pat-len pat-len regs)
              do (unless hit (return))
                 (when (and first-regs (< (aref (the fixnum-vector first-regs) 0) 0))
                   (replace (the fixnum-vector first-regs) regs))
                 (let ((m-end (aref regs 1)))
                   (cond
                     ((and (= m-end hit) (= hit min-next-pos))
                      (if (< hit pat-len)
                          (setf pos (%advance-empty-pos sap hit pat-len utf8))
                          (return)))
                     (t
                      (incf occ)
                      (if (if global-p (>= occ nth) (= occ nth))
                          (progn
                            (setf matched-p t)
                            (slab-append-sap out sap cursor hit)
                            (if (sspec-dynamic-rep-p spec)
                                (emit-replacement out sap (sspec-rep-ops spec) regs utf8)
                                (slab-append-u8 out (sspec-rep-bytes spec)))
                            (setf cursor m-end)
                            (unless global-p (return))
                            (if (= m-end hit)
                                (if (< m-end pat-len)
                                    (let ((np (%advance-empty-pos sap m-end pat-len utf8)))
                                      (slab-append-sap out sap m-end np)
                                      (setf cursor np pos np))
                                    (return))
                                (setf min-next-pos m-end pos m-end)))
                          (if (= m-end hit)
                              (setf min-next-pos hit
                                    pos (if (< hit pat-len)
                                            (%advance-empty-pos sap hit pat-len utf8)
                                            (return)))
                              (setf pos m-end)))))))
        (when matched-p
          (slab-append-sap out sap cursor pat-len))))
    (if matched-p
        (values (slab-buf out) (slab-len out) t)
        (values pat-buf pat-len nil))))

(defun %apply-y-to-buf (y-arg pat-buf pat-len utf8)
  "Apply y/// transliteration Y-ARG to PAT-BUF[0..PAT-LEN); returns (VALUES BUF LEN)."
  (declare (type y-spec y-arg) (type ub8-vector pat-buf) (type fixnum pat-len)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (or (yspec-byte-only-p y-arg) (not utf8))
    (let ((lut (yspec-lut y-arg)))
      (declare (type ub8-vector lut))
      (dotimes (i pat-len)
        (setf (aref pat-buf i) (aref lut (aref pat-buf i)))))
    (return-from %apply-y-to-buf (values pat-buf pat-len)))
  (let ((tbl (the hash-table (yspec-map-table y-arg)))
        (lut (yspec-lut y-arg))
        (out (make-out-slab :buf (make-array (max 64 (* 2 pat-len))
                                             :element-type '(unsigned-byte 8)))))
    (declare (type ub8-vector lut))
    (sb-sys:with-pinned-objects (pat-buf)
      (let ((sap (sb-sys:vector-sap pat-buf))
            (pos 0))
        (declare (type fixnum pos))
        (loop while (< pos pat-len)
              do (let ((b (sb-sys:sap-ref-8 sap pos)))
                   (if (< b 128)
                       (let ((mapped (aref lut b)))
                         (if (or (/= mapped b) (gethash b tbl))
                             (dolist (ob (code-to-utf8-bytes (or (gethash b tbl) b) t))
                               (slab-append-byte out ob))
                             (slab-append-byte out b))
                         (incf pos))
                       (multiple-value-bind (cp next)
                           (utf8-decode-sap sap pos pat-len)
                         (let ((mapped (gethash cp tbl)))
                           (if mapped
                               (dolist (ob (code-to-utf8-bytes mapped t))
                                 (slab-append-byte out ob))
                               (slab-append-sap out sap pos next)))
                         (setf pos next)))))))
    (values (slab-buf out) (slab-len out))))

(declaim (inline %emit-pat-slice))
(defun %emit-pat-slice (slab buf start end delim-p delim)
  (declare (type out-slab slab)
           (type ub8-vector buf)
           (type fixnum start end)
           (type (unsigned-byte 8) delim)
           (optimize (speed 3) (safety 0)))
  (let* ((n (- end start))
         (need (+ n (if delim-p 1 0))))
    (declare (type fixnum n need))
    (when (plusp need)
      (slab-ensure slab need)
      (let ((dst (slab-buf slab))
            (dpos (slab-len slab)))
        (declare (type ub8-vector dst) (type fixnum dpos))
        (when (plusp n)
          (replace dst buf :start1 dpos :start2 start :end2 end)
          (incf dpos n))
        (when delim-p
          (setf (aref dst dpos) delim)
          (incf dpos))
        (setf (slab-len slab) dpos)))))

(defun %emit-line-number (slab line-no delim)
  (let* ((s (princ-to-string line-no))
         (bytes (string-bytes s)))
    (slab-append-u8 slab bytes)
    (slab-append-byte slab delim)))

(defun %emit-l-escaped (slab buf len width delim)
  "Write pattern space BUF[0..LEN) in GNU sed `l' unambiguous form wrapped at WIDTH."
  (declare (type out-slab slab) (type ub8-vector buf) (type fixnum len width)
           (type (unsigned-byte 8) delim)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((col 0))
    (declare (type fixnum col))
    (flet ((emit-tok-byte (b)
             (when (and (plusp width) (>= col (1- width)))
               (slab-append-byte slab (char-code #\\))
               (slab-append-byte slab delim)
               (setf col 0))
             (slab-append-byte slab b)
             (incf col))
           (emit-tok-str (s)
             (let ((slen (length s)))
               (when (and (plusp width) (> (+ col slen) (1- width)))
                 (slab-append-byte slab (char-code #\\))
                 (slab-append-byte slab delim)
                 (setf col 0))
               (dotimes (k slen)
                 (slab-append-byte slab (char-code (char s k))))
               (incf col slen))))
      (dotimes (i len)
        (let ((b (aref buf i)))
          (case b
            (92 (emit-tok-str "\\\\"))
            (7  (emit-tok-str "\\a"))
            (8  (emit-tok-str "\\b"))
            (12 (emit-tok-str "\\f"))
            (10 (emit-tok-str "\\n"))
            (13 (emit-tok-str "\\r"))
            (9  (emit-tok-str "\\t"))
            (11 (emit-tok-str "\\v"))
            (t
             (if (<= 32 b 126)
                 (emit-tok-byte b)
                 (emit-tok-str (format nil "\\~3,'0o" b)))))))
      (emit-tok-byte (char-code #\$))
      (slab-append-byte slab delim))))

(defun %read-file-bytes-silent (fname)
  "Read entire FNAME into UB8-VECTOR, or return NIL if missing/unreadable."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (plusp (length (the string fname)))
    (ignore-errors
      (with-open-file (in fname :direction :input :element-type '(unsigned-byte 8)
                                :if-does-not-exist nil)
        (when in
          (let* ((sz (file-length in))
                 (buf (make-array sz :element-type '(unsigned-byte 8))))
            (read-sequence buf in)
            buf))))))

(defun %read-next-line-from-stream (stream delim)
  "Read one DELIM-delimited record (including DELIM if seen) from binary STREAM."
  (declare (type (unsigned-byte 8) delim)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when stream
    (let ((b (read-byte stream nil nil)))
      (when b
        (let ((out (make-array 128 :element-type '(unsigned-byte 8)
                                   :adjustable t :fill-pointer 0)))
          (vector-push-extend b out)
          (unless (= b delim)
            (loop for ch = (read-byte stream nil nil)
                  while ch
                  do (vector-push-extend ch out)
                     (when (= ch delim) (return))))
          (coerce out 'ub8-vector))))))

(defun sed-program-independent-p (program)
  "True when executing PROGRAM independently per file in -s mode has no
shared external write/read/exec file ordering dependencies."
  (declare (type sed-program program))
  (loop for cmd across (sed-program-commands program)
        for op = (sed-cmd-op cmd)
        never (or (member op '(#\w #\W #\r #\R #\e))
                  (and (char= op #\s)
                       (let ((spec (the subst-spec (sed-cmd-arg cmd))))
                         (or (sspec-write-file spec)
                             (sspec-exec-p spec)))))))

(declaim (ftype function make-debug-state-for debug-emit debug-input
                debug-buffer debug-visit debug-arrive debug-registers
                debug-after))

(defun run-program-on-sap (program sap len out-slab
                           &key (start-line 1) state (last-file-p t)
                                out-fd release-mmap-p (filename "-"))
  "Execute general SED-PROGRAM over SAP[0..LEN) appending output into OUT-SLAB.
When OUT-FD is non-NIL, flushes OUT-SLAB in 2 MiB chunks to bound memory on large files.
Returns (VALUES EXIT-STATUS LAST-LINE-NO QUIT-P WRITE-ERRNO)."
  (declare (type sed-program program)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len start-line)
           (type out-slab out-slab)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((cmds (sed-program-commands program))
         (ncmds (length cmds))
         (delim (sed-program-line-delim program))
         (quiet (sed-program-quiet-p program))
         (utf8 (sed-program-utf8 program))
         (posix (sed-program-posix program))
         (regs (make-array (* 2 (1+ +re-max-regnum+)) :element-type 'fixnum :initial-element -1))
         (in-range-vec (if (and state (vm-in-range state)
                                (= (length (the simple-vector (vm-in-range state))) ncmds))
                           (vm-in-range state)
                           (let ((v (make-array ncmds :initial-element nil)))
                             (dotimes (i ncmds v)
                               (let ((a1 (sed-cmd-addr1 (svref cmds i))))
                                 (when (and a1 (eq (sed-addr-kind a1) :line)
                                            (zerop (sed-addr-n1 a1)))
                                   (setf (svref v i) t)))))))
         (end-line-vec (if (and state (vm-range-end-line state)
                                (= (length (the fixnum-vector (vm-range-end-line state))) ncmds))
                           (vm-range-end-line state)
                           (make-array ncmds :element-type 'fixnum :initial-element -1)))
         (wfiles (if state
                     (or (vm-write-files state)
                         (setf (vm-write-files state) (make-hash-table :test 'equal)))
                     (make-hash-table :test 'equal)))
         (rfiles (if state
                     (or (vm-read-files state)
                         (setf (vm-read-files state) (make-hash-table :test 'equal)))
                     (make-hash-table :test 'equal)))
         (pat-buf (make-array 65536 :element-type '(unsigned-byte 8)))
         (pat-start 0)
         (pat-end 0)
         (pat-has-delim t)
         ;; -2 = unknown, -1 = known none, >= pat-start = exact byte offset in pat-buf
         (first-delim -1)
         (has-more-delims nil)
         (hold-buf (if state (vm-hold-buf state) (make-array 256 :element-type '(unsigned-byte 8))))
         (hold-len (if state (vm-hold-len state) 0))
         (subst-slab (make-out-slab :buf (make-array 65536 :element-type '(unsigned-byte 8))))
         (pos 0)
         (line-no (if state (vm-line-no state) (1- start-line)))
         (append-queue nil)
         (exit-code (if state (vm-exit-code state) 0))
         (quit-p (if state (vm-quit-p state) nil))
         (write-err nil)
         (resume-pc nil)
         (resume-flag nil)
         (dbg (when (sed-program-debug program)
                (make-debug-state-for program)))
         (dbg-regs (make-array (length regs) :element-type 'fixnum
                                             :initial-element -1))
         (released-to 0))
    (declare (type simple-vector cmds in-range-vec)
             (type fixnum-vector regs end-line-vec)
             (type ub8-vector pat-buf hold-buf)
             (type (unsigned-byte 8) delim)
             (type fixnum ncmds pat-start pat-end first-delim hold-len pos
                    line-no exit-code released-to))
    (unwind-protect
         (labels ((normalize-pat ()
                    "Shift active pattern slice to offset 0 when non-zero."
                    (when (plusp pat-start)
                      (let ((n (- pat-end pat-start)))
                        (declare (type fixnum n))
                        (when (plusp n)
                          (replace pat-buf pat-buf :start1 0 :start2 pat-start :end2 pat-end))
                        (when (>= first-delim 0)
                          (decf first-delim pat-start))
                        (setf pat-start 0
                              pat-end n))))
                  (ensure-pat-fresh (need)
                    (declare (type fixnum need))
                    (setf pat-start 0)
                    (when (> need (length pat-buf))
                      (setf pat-buf (make-array (max need (ash (length pat-buf) 1))
                                                :element-type '(unsigned-byte 8)))))
                  (ensure-pat-append (extra)
                    (declare (type fixnum extra))
                    (when (> (+ pat-end extra) (length pat-buf))
                      (normalize-pat)
                      (when (> (+ pat-end extra) (length pat-buf))
                        (let ((new-buf (make-array (max (+ pat-end extra)
                                                        (ash (length pat-buf) 1))
                                                   :element-type '(unsigned-byte 8))))
                          (when (plusp pat-end)
                            (replace new-buf pat-buf :end2 pat-end))
                          (setf pat-buf new-buf)))))
                  (ensure-hold (need)
                    (declare (type fixnum need))
                    (when (> need (length hold-buf))
                      (let ((new-buf (make-array (max need (ash (length hold-buf) 1))
                                                 :element-type '(unsigned-byte 8))))
                        (when (plusp hold-len)
                          (replace new-buf hold-buf :end2 hold-len))
                        (setf hold-buf new-buf))))
                  (find-first-delim ()
                    (if (>= first-delim -1)
                        first-delim
                        (let ((nl (simd-find-u8-ub8-forward pat-buf pat-start pat-end delim)))
                          (declare (type fixnum nl))
                          (setf first-delim nl)
                          nl)))
                  (cmd-active-fast-p (cmd pc)
                    (declare (type sed-cmd cmd) (type fixnum pc))
                    (let ((a1 (sed-cmd-addr1 cmd)))
                      (cond
                        ((null a1)
                         (not (sed-cmd-negated cmd)))
                        ((and (null (sed-cmd-addr2 cmd))
                              (eq (sed-addr-kind a1) :last))
                         (let ((hit (and (>= pos len) last-file-p)))
                           (if (sed-cmd-negated cmd) (not hit) hit)))
                        (t
                         (normalize-pat)
                         (%cmd-active-p cmd pc in-range-vec end-line-vec
                                        line-no (and (>= pos len) last-file-p)
                                        pat-buf pat-end regs)))))
                  (get-write-stream (fname)
                    (or (gethash fname wfiles)
                        (setf (gethash fname wfiles)
                              (open fname :direction :output
                                          :element-type '(unsigned-byte 8)
                                          :if-exists :supersede
                                          :if-does-not-exist :create))))
                  (write-slice-to-file (fname s e add-delim)
                    (declare (type fixnum s e))
                    (when (plusp (length (the string fname)))
                      (let ((st (get-write-stream fname)))
                        (when (> e s)
                          (write-sequence pat-buf st :start s :end e))
                        (when add-delim
                          (write-byte delim st)))))
                  (get-read-stream (fname)
                    (multiple-value-bind (st found) (gethash fname rfiles)
                      (if found
                          st
                          (setf (gethash fname rfiles)
                                (and (plusp (length (the string fname)))
                                     (ignore-errors
                                       (open fname :direction :input
                                                   :element-type '(unsigned-byte 8)
                                                   :if-does-not-exist nil)))))))
                  (read-next-line ()
                    (when (>= pos len)
                      (return-from read-next-line nil))
                    (let* ((nl (simd-find-u8-sap-forward sap pos len delim))
                           (cend (if (< nl 0) len nl))
                           (clen (- cend pos)))
                      (declare (type fixnum nl cend clen))
                      (incf line-no)
                      (ensure-pat-fresh clen)
                      (when (plusp clen)
                        (sb-kernel:copy-ub8-from-system-area sap pos pat-buf 0 clen))
                      (setf pat-end clen
                            pat-has-delim (>= nl 0)
                            first-delim -1
                            has-more-delims nil
                            pos (if (< nl 0) len (1+ nl)))
                      t))
                  (defer-cycle (at flag)
                    "Keep the cycle for the next input when more follows."
                    (declare (type fixnum at))
                    (when (and state (not last-file-p))
                      (normalize-pat)
                      (setf (vm-resume-pc state) at
                            (vm-resume-pat state) (subseq pat-buf 0 pat-end)
                            (vm-resume-flag state) flag
                            (vm-resume-queue state) append-queue
                            append-queue nil)
                      t))
                  (flush-append-queue ()
                    (when append-queue
                      (dolist (item (nreverse append-queue))
                        (let ((kind (car item))
                              (bytes (cdr item)))
                          (slab-append-u8 out-slab bytes)
                          (when (eq kind :line)
                            (slab-append-byte out-slab delim))))
                      (setf append-queue nil)))
                  (maybe-flush-slab ()
                    (when (and out-fd (>= (slab-len out-slab) (* 2 1024 1024)))
                      (sb-sys:with-pinned-objects ((slab-buf out-slab))
                        (let ((werr (full-write out-fd
                                                (sb-sys:vector-sap (slab-buf out-slab))
                                                (slab-len out-slab))))
                          (when werr
                            (setf write-err werr quit-p t))))
                      (setf (slab-len out-slab) 0)
                      (when release-mmap-p
                        (setf released-to (%release-mmap-prefix sap released-to pos)))))
                  (exec-pattern-space ()
                    (let* ((cmd-bytes (subseq pat-buf pat-start pat-end))
                           (out (%run-shell-command cmd-bytes))
                           (olen (length out)))
                      ;; GNU sed strips one trailing newline (or delim) from command stdout.
                      (when (and (plusp olen) (= (aref out (1- olen)) delim))
                        (decf olen))
                      (ensure-pat-fresh olen)
                      (when (plusp olen)
                        (replace pat-buf out :end2 olen))
                      (setf pat-end olen
                            first-delim -2
                            has-more-delims t))))
           (declare (inline cmd-active-fast-p find-first-delim maybe-flush-slab))
           (when (and state (vm-resume-pc state))
             ;; Finish the cycle that n or N left at the end of the last file.
             (let* ((saved (vm-resume-pat state))
                    (n (length saved)))
               (ensure-pat-fresh n)
               (replace pat-buf saved)
               (setf pat-end n
                     pat-has-delim t
                     first-delim -2
                     has-more-delims t
                     resume-pc (vm-resume-pc state)
                     resume-flag (vm-resume-flag state)
                     append-queue (vm-resume-queue state)
                     (vm-resume-pc state) nil
                     (vm-resume-pat state) nil
                     (vm-resume-queue state) nil)))
           (loop while (and (not quit-p) (or resume-pc (read-next-line)))
                 do (let ((pc (or resume-pc 0))
                          (resuming (and resume-pc t))
                          (suppress-autoprint nil)
                          (subst-since-branch resume-flag)
                          (dbg-quit nil))
                      (declare (type fixnum pc))
                      (setf resume-pc nil
                            resume-flag nil)
                      (when (and dbg (not resuming))
                        (debug-input out-slab filename line-no)
                        (debug-buffer out-slab "PATTERN: " pat-buf pat-start pat-end))
                      (loop while (and (< pc ncmds) (not write-err))
                            for cmd of-type sed-cmd = (svref cmds pc)
                            do (when (and dbg (not resuming))
                                 (debug-visit out-slab dbg pc cmd))
                               (if (and (not resuming)
                                        (not (cmd-active-fast-p cmd pc)))
                                   (setf pc (if (char= (sed-cmd-op cmd) #\{)
                                                (the fixnum (sed-cmd-arg cmd))
                                                (1+ pc)))
                                   (progn
                                    (ecase (sed-cmd-op cmd)
                                     ((#\{ #\}) (incf pc))
                                     (#\d (setf suppress-autoprint t) (return))
                                     (#\D
                                      (let ((nl (find-first-delim)))
                                        (declare (type fixnum nl))
                                        (cond
                                          ((< nl 0)
                                           (setf suppress-autoprint t
                                                 dbg-quit t)
                                           (return))
                                          (t
                                           (setf pat-start (1+ nl)
                                                 first-delim (if has-more-delims -2 -1)
                                                 pc 0)))))
                                     (#\p
                                      (%emit-pat-slice out-slab pat-buf pat-start pat-end
                                                       pat-has-delim delim)
                                      (incf pc))
                                     (#\P
                                      (let ((nl (find-first-delim)))
                                        (declare (type fixnum nl))
                                        (%emit-pat-slice out-slab pat-buf pat-start
                                                         (if (< nl 0) pat-end nl)
                                                         (if (< nl 0) pat-has-delim t)
                                                         delim))
                                      (incf pc))
                                     (#\l
                                      (normalize-pat)
                                      (%emit-l-escaped out-slab pat-buf pat-end
                                                       (sed-cmd-exit-code cmd) delim)
                                      (incf pc))
                                     (#\=
                                      (%emit-line-number out-slab line-no delim)
                                      (incf pc))
                                     (#\q
                                      (setf exit-code (sed-cmd-exit-code cmd) quit-p t
                                            dbg-quit t)
                                      (return))
                                     (#\Q
                                      (setf exit-code (sed-cmd-exit-code cmd)
                                            quit-p t
                                            dbg-quit t
                                            suppress-autoprint t)
                                      (return))
                                     (#\n
                                      (when (and (>= pos len) (defer-cycle pc subst-since-branch))
                                        (setf suppress-autoprint t
                                              dbg-quit t)
                                        (return))
                                      (unless quiet
                                        (%emit-pat-slice out-slab pat-buf pat-start pat-end
                                                         pat-has-delim delim))
                                      (flush-append-queue)
                                      (unless (read-next-line)
                                        (setf suppress-autoprint t)
                                        (return))
                                      (setf subst-since-branch nil)
                                      (incf pc))
                                     (#\N
                                      (when (and (>= pos len) (defer-cycle pc subst-since-branch))
                                        (setf suppress-autoprint t
                                              dbg-quit t)
                                        (return))
                                      (when (>= pos len)
                                        (when dbg
                                          (debug-emit out-slab
                                                      (format nil "END-OF-CYCLE:~%"))
                                          (setf dbg-quit t))
                                        (unless (or quiet posix)
                                          (%emit-pat-slice out-slab pat-buf pat-start pat-end
                                                           pat-has-delim delim))
                                        (setf suppress-autoprint t)
                                        (return))
                                      (let* ((old-delim pat-has-delim)
                                             (nl (simd-find-u8-sap-forward sap pos len delim))
                                             (cend (if (< nl 0) len nl))
                                             (clen (- cend pos))
                                             (add-len (+ (if old-delim 1 0) clen)))
                                        (declare (type fixnum nl cend clen add-len))
                                        (incf line-no)
                                        (setf subst-since-branch nil)
                                        (ensure-pat-append add-len)
                                        (let ((sep-at pat-end))
                                          (declare (type fixnum sep-at))
                                          (when old-delim
                                            (setf (aref pat-buf sep-at) delim)
                                            (cond
                                              ((= first-delim -1)
                                               (setf first-delim sep-at
                                                     has-more-delims nil))
                                              ((>= first-delim 0)
                                               (setf has-more-delims t))))
                                          (when (plusp clen)
                                            (sb-kernel:copy-ub8-from-system-area
                                             sap pos pat-buf (+ sep-at (if old-delim 1 0)) clen))
                                          (setf pat-end (+ sep-at add-len)
                                                pat-has-delim (>= nl 0)
                                                pos (if (< nl 0) len (1+ nl)))))
                                      (incf pc))
                                     (#\h
                                      (let ((n (- pat-end pat-start)))
                                        (declare (type fixnum n))
                                        (ensure-hold n)
                                        (when (plusp n)
                                          (replace hold-buf pat-buf :start2 pat-start :end2 pat-end))
                                        (setf hold-len n))
                                      (incf pc))
                                     (#\H
                                      (let* ((n (- pat-end pat-start))
                                             (new-len (+ hold-len 1 n)))
                                        (declare (type fixnum n new-len))
                                        (ensure-hold new-len)
                                        (setf (aref hold-buf hold-len) delim)
                                        (when (plusp n)
                                          (replace hold-buf pat-buf
                                                   :start1 (1+ hold-len)
                                                   :start2 pat-start :end2 pat-end))
                                        (setf hold-len new-len))
                                      (incf pc))
                                     (#\g
                                      (ensure-pat-fresh hold-len)
                                      (when (plusp hold-len)
                                        (replace pat-buf hold-buf :end2 hold-len))
                                      (setf pat-end hold-len
                                            first-delim -2
                                            has-more-delims t)
                                      (incf pc))
                                     (#\G
                                      (ensure-pat-append (1+ hold-len))
                                      (setf (aref pat-buf pat-end) delim)
                                      (when (plusp hold-len)
                                        (replace pat-buf hold-buf
                                                 :start1 (1+ pat-end) :end2 hold-len))
                                      (incf pat-end (1+ hold-len))
                                      (setf first-delim -2
                                            has-more-delims t)
                                      (incf pc))
                                     (#\x
                                      (let* ((n (- pat-end pat-start))
                                             (tmp (subseq pat-buf pat-start pat-end)))
                                        (declare (type fixnum n))
                                        (ensure-pat-fresh hold-len)
                                        (when (plusp hold-len)
                                          (replace pat-buf hold-buf :end2 hold-len))
                                        (setf pat-end hold-len
                                              first-delim -2
                                              has-more-delims t)
                                        (ensure-hold n)
                                        (when (plusp n)
                                          (replace hold-buf tmp :end2 n))
                                        (setf hold-len n))
                                      (incf pc))
                                     (#\z
                                      (setf pat-start 0
                                            pat-end 0
                                            first-delim -1
                                            has-more-delims nil)
                                      (incf pc))
                                     (#\s
                                      (normalize-pat)
                                      (let ((spec (sed-cmd-arg cmd)))
                                        (when dbg
                                          (setf (aref dbg-regs 0) -1))
                                        (multiple-value-bind (nb nlen matched)
                                            (%apply-subst-to-buf spec pat-buf pat-end
                                                                 regs utf8 subst-slab
                                                                 dbg-regs)
                                          (when (and dbg (not matched) (sspec-regexp spec)
                                                     (>= (aref dbg-regs 0) 0))
                                            (debug-registers
                                             out-slab dbg-regs
                                             (re-group-count (sspec-regexp spec))
                                             pat-buf))
                                          (when matched
                                            (when dbg
                                              (debug-registers
                                               out-slab dbg-regs
                                               (if (sspec-regexp spec)
                                                   (re-group-count (sspec-regexp spec))
                                                   0)
                                               pat-buf))
                                            (setf subst-since-branch t)
                                            (ensure-pat-fresh nlen)
                                            (when (plusp nlen)
                                              (replace pat-buf nb :end2 nlen))
                                            (setf pat-end nlen
                                                  first-delim -2
                                                  has-more-delims t)
                                            (when (sspec-exec-p spec)
                                              (exec-pattern-space))
                                            (when (sspec-print-p spec)
                                              (%emit-pat-slice out-slab pat-buf 0 pat-end
                                                               pat-has-delim delim))
                                            (when (sspec-write-file spec)
                                              (write-slice-to-file (sspec-write-file spec)
                                                                   0 pat-end pat-has-delim)))))
                                      (incf pc))
                                     (#\y
                                      (normalize-pat)
                                      (multiple-value-bind (nb nlen)
                                          (%apply-y-to-buf (sed-cmd-arg cmd) pat-buf pat-end utf8)
                                        (unless (eq nb pat-buf)
                                          (ensure-pat-fresh nlen)
                                          (when (plusp nlen)
                                            (replace pat-buf nb :end2 nlen)))
                                        (setf pat-end nlen
                                              first-delim -2
                                              has-more-delims t))
                                      (incf pc))
                                     (#\a
                                      (push (cons :line (sed-cmd-arg cmd)) append-queue)
                                      (incf pc))
                                     (#\i
                                      (slab-append-u8 out-slab (sed-cmd-arg cmd))
                                      (slab-append-byte out-slab delim)
                                      (incf pc))
                                     (#\c
                                      (when (or (null (sed-cmd-addr2 cmd))
                                                (not (eq (svref in-range-vec pc) t)))
                                        (slab-append-u8 out-slab (sed-cmd-arg cmd))
                                        (slab-append-byte out-slab delim))
                                      (setf suppress-autoprint t)
                                      (return))
                                     (#\r
                                      (let ((bytes (%read-file-bytes-silent (sed-cmd-arg cmd))))
                                        (when (and bytes (plusp (length bytes)))
                                          (push (cons :raw bytes) append-queue)))
                                      (incf pc))
                                     (#\R
                                      (let ((line (%read-next-line-from-stream
                                                   (get-read-stream (sed-cmd-arg cmd))
                                                   delim)))
                                        (when line
                                          (push (cons :raw line) append-queue)))
                                      (incf pc))
                                     (#\w
                                      (write-slice-to-file (sed-cmd-arg cmd)
                                                           pat-start pat-end pat-has-delim)
                                      (incf pc))
                                     (#\W
                                      (let ((nl (find-first-delim)))
                                        (declare (type fixnum nl))
                                        (write-slice-to-file (sed-cmd-arg cmd)
                                                             pat-start
                                                             (if (< nl 0) pat-end nl)
                                                             (if (< nl 0) pat-has-delim t)))
                                      (incf pc))
                                     (#\b
                                      (setf pc (the fixnum (sed-cmd-arg cmd))))
                                     (#\t
                                      (if subst-since-branch
                                          (setf subst-since-branch nil
                                                pc (the fixnum (sed-cmd-arg cmd)))
                                          (incf pc)))
                                     (#\T
                                      (if (not subst-since-branch)
                                          (setf pc (the fixnum (sed-cmd-arg cmd)))
                                          (progn
                                            (setf subst-since-branch nil)
                                            (incf pc))))
                                     (#\e
                                      (let ((arg (sed-cmd-arg cmd)))
                                        (if arg
                                            (let ((out (%run-shell-command (the ub8-vector arg))))
                                              (when (plusp (length out))
                                                (slab-append-u8 out-slab out)))
                                            (exec-pattern-space)))
                                      (incf pc))
                                     (#\F
                                      (let ((fbytes (string-bytes filename)))
                                        (slab-append-u8 out-slab fbytes)
                                        (slab-append-byte out-slab delim))
                                      (incf pc)))
                                    (when dbg
                                      (debug-after out-slab (sed-cmd-op cmd)
                                                   pat-buf pat-start pat-end
                                                   hold-buf hold-len))))
                            (setf resuming nil)
                            (maybe-flush-slab))
                      (when dbg
                        (when (>= pc ncmds)
                          (debug-arrive out-slab dbg ncmds))
                        (unless dbg-quit
                          (debug-emit out-slab (format nil "END-OF-CYCLE:~%"))))
                      (unless (or quiet suppress-autoprint write-err)
                        (%emit-pat-slice out-slab pat-buf pat-start pat-end
                                         pat-has-delim delim))
                      (flush-append-queue)
                      (maybe-flush-slab))))
      (if state
          (progn
            (setf (vm-line-no state) line-no
                  (vm-hold-buf state) hold-buf
                  (vm-hold-len state) hold-len
                  (vm-in-range state) in-range-vec
                  (vm-range-end-line state) end-line-vec
                  (vm-exit-code state) exit-code
                  (vm-quit-p state) quit-p)
            (maphash (lambda (k s) (declare (ignore k)) (ignore-errors (force-output s)))
                     wfiles)
            (when last-file-p
              (close-vm-state-files state)))
          (progn
            (maphash (lambda (k s) (declare (ignore k)) (ignore-errors (force-output s) (close s)))
                     wfiles)
            (maphash (lambda (k s) (declare (ignore k)) (when s (ignore-errors (close s))))
                     rfiles))))
    (values (if write-err +exit-fatal+ exit-code) (1+ line-no) quit-p write-err)))

;;; script.cl ends here

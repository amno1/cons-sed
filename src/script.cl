;;; script.cl --- sed script parser and fast-path detection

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
;; All other scripts run through the general interpreter, in interpreter.cl.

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
  (declare (type (simple-array character (*)) message))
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

(declaim (inline sr-peek sr-next sr-skip-hspaces))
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

(defstruct (delim-scan (:conc-name ds-) (:copier nil))
  "What has been read of a delimited string, and where the reader is in a
bracket expression: NIL outside one, :AFTER-OPEN just after the `[',
:AFTER-NEG just after the `[^', and :IN inside.  BRACKET-SUB is the
character of a `[:', `[.' or `[=' sub-bracket that is open, or NIL."
  (out (make-array 32 :element-type 'character :adjustable t :fill-pointer 0)
   :type (and (vector character) (not simple-array)))
  (bracket-state nil)
  (bracket-sub nil))

(declaim (inline %ds-push))
(defun %ds-push (ds ch)
  "Add the character CH to what DS has read."
  (declare (type delim-scan ds))
  (vector-push-extend ch (ds-out ds)))

(defun %ds-escape (sr ds delim translate-n brackets keep-escapes)
  "Read what follows a backslash in the script SR, and add it to DS.  The
other arguments are those of SR-READ-DELIMITED."
  (declare (type delim-scan ds))
  (let ((next (sr-next sr))
        (bracket-state (ds-bracket-state ds)))
    (unless next
      (error 'sed-script-error :message "unterminated `\\'"))
    (cond
      ((and (null bracket-state) (char= next delim))
       (%ds-push ds delim))
      ((and translate-n (char= next #\n))
       (%ds-push ds #\Newline))
      ((char= next #\\)
       (%ds-push ds #\\)
       (when keep-escapes
         (%ds-push ds #\\)))
      ((and brackets (null bracket-state)
            (member next '(#\x #\o #\d #\c))
            (numeric-escape (sr-text sr) (1- (sr-pos sr))))
       (multiple-value-bind (code end)
           (numeric-escape (sr-text sr) (1- (sr-pos sr)))
         ;; GNU sed hands the decoded character to the regexp as is.
         (%ds-push ds (code-char code))
         (setf (sr-pos sr) end)))
      (t
       (when keep-escapes
         (%ds-push ds #\\))
       (%ds-push ds next)))
    (when (member bracket-state '(:after-open :after-neg))
      (setf (ds-bracket-state ds) :in))))

(defun %ds-in-bracket (sr ds ch)
  "Add the character CH, read inside a bracket expression of the script SR, to
DS, and follow what it does to the bracket expression."
  (declare (type delim-scan ds))
  (let ((state (ds-bracket-state ds))
        (sub (ds-bracket-sub ds)))
    (cond
      (sub
       (%ds-push ds ch)
       (when (and (char= ch sub) (eql (sr-peek sr) #\]))
         (%ds-push ds (sr-next sr))
         (setf (ds-bracket-sub ds) nil))
       (setf (ds-bracket-state ds) :in))
      ((and (eq state :after-open) (char= ch #\^))
       (%ds-push ds ch)
       (setf (ds-bracket-state ds) :after-neg))
      ((and (member state '(:after-open :after-neg)) (char= ch #\]))
       (%ds-push ds ch)
       (setf (ds-bracket-state ds) :in))
      ((and (char= ch #\[) (member (sr-peek sr) '(#\: #\. #\=)))
       (setf (ds-bracket-sub ds) (sr-next sr)
             (ds-bracket-state ds) :in)
       (%ds-push ds #\[)
       (%ds-push ds (ds-bracket-sub ds)))
      ((char= ch #\])
       (%ds-push ds ch)
       (setf (ds-bracket-state ds) nil))
      (t
       (%ds-push ds ch)
       (setf (ds-bracket-state ds) :in)))))

(defun sr-read-delimited (sr delim &key (translate-n t) (brackets t)
                                        (keep-escapes t)
                                        (what "'s' command"))
  "Read the characters of the script SR up to an unescaped DELIM, and return
them as a string.  WHAT names the command for the error if there is no DELIM.
With BRACKETS, which is for regexes, a DELIM inside a bracket expression does
not end the string.  With TRANSLATE-N, `\\n' is a newline.  Without
KEEP-ESCAPES, which is for `y///', `\\\\' becomes `\\' and `\\x' becomes `x'."
  ;; Builds pattern/replacement strings dynamically.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with ds = (make-delim-scan)
        for ch = (sr-next sr)
        do (cond
             ((null ch)
              (error 'sed-script-error
                     :message (format nil "unterminated ~a" what)))
             ((and (null (ds-bracket-state ds)) (char= ch delim))
              (loop-finish))
             ((char= ch #\\)
              (%ds-escape sr ds delim translate-n brackets keep-escapes))
             ((and brackets (ds-bracket-state ds))
              (%ds-in-bracket sr ds ch))
             ((and brackets (char= ch #\[))
              (setf (ds-bracket-state ds) :after-open
                    (ds-bracket-sub ds) nil)
              (%ds-push ds ch))
             (t
              (%ds-push ds ch)))
        finally (return (coerce (ds-out ds) 'simple-string))))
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

(defstruct (subst-flags (:conc-name sf-) (:copier nil))
  "The options after an `s' command."
  (global-p nil)
  (print-p nil)
  (case-fold nil)
  (multiline nil)
  (exec-p nil)
  (nth 1 :type fixnum)
  (number-p nil)
  (write-file nil))

(defun %sr-error (sr message &optional (skip 0))
  "Signal a script error with MESSAGE, after SKIP characters of the script SR."
  (incf (sr-pos sr) skip)
  (error 'sed-script-error :message message))

(defun %sr-check-sandbox (sr)
  "Signal an error if the script SR is read in sandbox mode."
  (when (sr-sandbox sr)
    (%sr-error sr "e/r/w commands disabled in sandbox mode")))

(defun %sr-read-write-file (sr)
  "Read the file name of the `w' option of an `s' command from the script SR,
which is the rest of the line."
  (sr-skip-hspaces sr)
  (let ((start (sr-pos sr)))
    (loop for c = (sr-peek sr)
          while (and c (char/= c #\Newline))
          do (incf (sr-pos sr)))
    (let ((name (string-right-trim '(#\Space #\Tab)
                                   (subseq (sr-text sr) start (sr-pos sr)))))
      (when (zerop (length name))
        (%sr-error sr "missing filename in r/R/w/W commands"))
      name)))

(defun %sr-subst-flag (sr flags ch)
  "Read the option CH of an `s' command from the script SR into FLAGS.  Return
true if it ends the options."
  (declare (type subst-flags flags)
           (type character ch))
  (let ((posix (sr-posix sr)))
    (cond
      ((member ch '(#\Space #\Tab))
       (incf (sr-pos sr))
       nil)
      ((member ch '(#\Newline #\; #\} #\#))
       t)
      ((char= ch #\g)
       (when (sf-global-p flags)
         (%sr-error sr "multiple 'g' options to 's' command" 1))
       (setf (sf-global-p flags) t)
       (incf (sr-pos sr))
       nil)
      ((char= ch #\p)
       (when (sf-print-p flags)
         (%sr-error sr "multiple 'p' options to 's' command" 1))
       (setf (sf-print-p flags) t)
       (incf (sr-pos sr))
       nil)
      ((and (member ch '(#\i #\I)) (not posix))
       (setf (sf-case-fold flags) t)
       (incf (sr-pos sr))
       nil)
      ((and (member ch '(#\m #\M)) (not posix))
       (setf (sf-multiline flags) t)
       (incf (sr-pos sr))
       nil)
      ((and (char= ch #\e) (not posix))
       (%sr-check-sandbox sr)
       (setf (sf-exec-p flags) t)
       (incf (sr-pos sr))
       nil)
      ((char<= #\0 ch #\9)
       (when (sf-number-p flags)
         (%sr-error sr "multiple number options to 's' command" 1))
       (setf (sf-nth flags) (sr-read-uint sr)
             (sf-number-p flags) t)
       (when (zerop (sf-nth flags))
         (%sr-error sr "number option to 's' command may not be zero"))
       nil)
      ((char= ch #\w)
       (%sr-check-sandbox sr)
       (incf (sr-pos sr))
       (setf (sf-write-file flags) (%sr-read-write-file sr))
       t)
      (t
       (%sr-error sr "unknown option to 's'" 1)))))

(defun %sr-read-subst-flags (sr)
  "Read the options after an `s' command from the script SR.  Return them as a
SUBST-FLAGS."
  (loop with flags = (make-subst-flags)
        for ch = (sr-peek sr)
        while (and ch (not (%sr-subst-flag sr flags ch)))
        finally (return flags)))

(defun %sr-subst-regex (sr pat flags)
  "The compiled regexp for the pattern PAT of an `s' command read from the
script SR, with the options FLAGS.  An empty PAT is the last regexp."
  (declare (type subst-flags flags)
           (type string pat))
  (if (zerop (length pat))
      (or (sr-last-regex sr)
          (%sr-error sr "no previous regular expression"))
      (cached-compile-regexp pat :dialect (sr-dialect sr)
                                 :case-fold (sf-case-fold flags)
                                 :posix (sr-posix sr)
                                 :utf8 (sr-utf8 sr)
                                 :line-delim (sr-line-delim sr)
                                 :multiline (sf-multiline flags))))

(defun sr-read-subst-cmd (sr addr1 addr2 negated quiet-p)
  "Read an `s' command, after the s, from the script SR, and return it as a
command with the addresses ADDR1 and ADDR2, which is NEGATED if it had a `!'.
QUIET-P is true if the script is run with -n."
  (let ((delim (or (sr-next sr)
                   (%sr-error sr "unterminated 's' command"))))
    (when (member delim '(#\Newline #\\))
      (%sr-error sr "delimiter cannot be newline or backslash"))
    (let* ((pat (sr-read-delimited sr delim))
           (rep (sr-read-delimited sr delim :translate-n nil :brackets nil))
           (flags (%sr-read-subst-flags sr))
           (re (%sr-subst-regex sr pat flags)))
      (setf (sr-last-regex sr) re)
      (%check-references rep (re-group-count re))
      (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated
                    :op #\s
                    :arg (build-subst-spec re rep
                                           :global-p (sf-global-p flags)
                                           :quiet-p quiet-p
                                           :print-p (sf-print-p flags)
                                           :nth (sf-nth flags)
                                           :line-delim (sr-line-delim sr)
                                           :utf8 (sr-utf8 sr)
                                           :posix (sr-posix sr)
                                           :write-file (sf-write-file flags)
                                           :exec-p (sf-exec-p flags))))))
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
  (loop with start = (sr-pos sr)
        for ch = (sr-peek sr)
        while (and ch (not (member ch '(#\Space #\Tab #\Newline #\; #\} #\#))))
        do (incf (sr-pos sr))
        finally (return (subseq (sr-text sr) start (sr-pos sr)))))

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

;;; script.cl ends here

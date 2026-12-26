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

(defconstant +o-cloexec+ #+linux #x80000 #-linux 0)
(defparameter *sed-compat-version* '(4 10))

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

(defun %ds-decode (sr ds)
  "Add to DS the character of the control or numeric escape whose letter was
just read from the script SR, and go past the escape.  Return true if there
was one."
  (declare (type delim-scan ds))
  (multiple-value-bind (code end)
      (char-escape (sr-text sr) (1- (sr-pos sr)))
    (when code
      ;; GNU sed hands the decoded character to the regexp as is.
      (%ds-push ds (code-char code))
      (setf (sr-pos sr) end))))

(defun %ds-escape (sr ds delim decode keep-escapes)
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
      ((char= next #\\)
       (%ds-push ds #\\)
       (when keep-escapes
         (%ds-push ds #\\)))
      ;; --posix leaves escapes in a bracket expression as they are.
      ;; The test reads the escape, if there is one.
      ((and decode
            (not (and bracket-state (sr-posix sr)))
            (%ds-decode sr ds)))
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

(defun sr-read-delimited (sr delim &key (decode t) (brackets t)
                                        (keep-escapes t)
                                        (what "'s' command"))
  "Read the characters of the script SR up to an unescaped DELIM, and return
them as a string.  WHAT names the command for the error if there is no DELIM.
With BRACKETS, which is for regexes, a DELIM inside a bracket expression does
not end the string.  With DECODE, control and numeric escapes such as `\\t' and
`\\x41' become the character they stand for.  Without KEEP-ESCAPES, which is
for `y///', `\\\\' becomes `\\' and another escaped character stands for
itself."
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
              (%ds-escape sr ds delim decode keep-escapes))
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
    (when (eql delim #\Newline)
      (%sr-error sr "delimiter cannot be newline"))
    (let* ((pat (sr-read-delimited sr delim))
           (rep (sr-read-delimited sr delim :decode nil :brackets nil))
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
                   (%sr-error sr "unterminated 'y' command"))))
    (when (eql delim #\Newline)
      (%sr-error sr "delimiter cannot be newline"))
    (let* ((src (sr-read-delimited sr delim :brackets nil :keep-escapes nil
                                            :what "'y' command"))
           (dst (sr-read-delimited sr delim :brackets nil :keep-escapes nil
                                            :what "'y' command")))
      (unless (= (length src) (length dst))
        (error 'sed-script-error :message "'y' command strings have different lengths"))
      (sr-end-of-command sr)
      (make-sed-cmd :addr1 addr1 :addr2 addr2 :negated negated
                    :op #\y :arg (%build-y-spec src dst)))))

(defun %text-add (sr out ch)
  "Add the bytes of the character CH of the script SR to the text OUT."
  (declare (type (vector (unsigned-byte 8)) out))
  (dolist (byte (code-to-utf8-bytes (char-code ch) (sr-utf8 sr)))
    (vector-push-extend byte out)))

(defun %text-escape (sr out)
  "Read what follows a backslash in the text of a, i or c from the script SR,
and add its bytes to OUT.  Return false if the script ends there."
  (declare (type (vector (unsigned-byte 8)) out))
  (let ((next (sr-next sr)))
    (when next
      (multiple-value-bind (code end)
          ;; A `\\c' that ends a line does not take the newline.
          (unless (and (char= next #\c) (member (sr-peek sr) '(nil #\Newline)))
            (char-escape (sr-text sr) (1- (sr-pos sr))))
        (cond
          (code
           (vector-push-extend code out)
           (setf (sr-pos sr) end))
          (t
           (%text-add sr out next))))
      t)))

(defun sr-read-text-arg (sr)
  "Read the text of an a, i or c command from the script SR, and return its
bytes.  A backslash may come before the text, and before each newline in it."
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
  (loop with out = (make-array 32 :element-type '(unsigned-byte 8)
                                  :adjustable t :fill-pointer 0)
        for ch = (sr-next sr)
        do (cond
             ((or (null ch) (char= ch #\Newline))
              (loop-finish))
             ((char/= ch #\\)
              (%text-add sr out ch))
             ((not (%text-escape sr out))
              (loop-finish)))
        finally (return (coerce out '(simple-array (unsigned-byte 8) (*))))))

(defun sr-read-label-arg (sr)
  (sr-skip-hspaces sr)
  (loop with start = (sr-pos sr)
        for ch = (sr-peek sr)
        while (and ch (not (member ch '(#\Space #\Tab #\Newline #\; #\} #\#))))
        do (incf (sr-pos sr))
        finally (return (subseq (sr-text sr) start (sr-pos sr)))))

(defmacro %with-cmd ((op a1 a2 neg) cmd &body body)
  "Run BODY with OP, A1, A2 and NEG bound to the command letter, the two
addresses and the negation of the command CMD."
  `(let ((,op (sed-cmd-op ,cmd))
         (,a1 (sed-cmd-addr1 ,cmd))
         (,a2 (sed-cmd-addr2 ,cmd))
         (,neg (sed-cmd-negated ,cmd)))
     (declare (ignorable ,op ,a1 ,a2 ,neg))
     ,@body))

(declaim (inline %addr-kind-p %not-fast))
(defun %addr-kind-p (addr kind)
  "True if ADDR is an address of the kind KIND."
  (and addr (eq (sed-addr-kind addr) kind)))

(defun %not-fast ()
  "The values of a program that has no fast kernel, as a list."
  (list nil nil nil))

(defun %plain-subst-p (spec quiet-p)
  "True if the substitution SPEC prints what the fast kernels print: the
first match, no `w' or `e' option, and the `p' option exactly when QUIET-P."
  (and (= (sspec-nth spec) 1)
       (null (sspec-write-file spec))
       (not (sspec-exec-p spec))
       (if quiet-p (sspec-print-p spec) (not (sspec-print-p spec)))))

(defun %line-range-end (a1 a2)
  "The last line of the range from the line address A1 to A2, which is a line
address or NIL."
  (if a2
      (max (sed-addr-n1 a1) (sed-addr-n1 a2))
      (sed-addr-n1 a1)))

(defun %line-range-p (a1 a2)
  "True if A1 is a line address from 1 on, and A2 is one too or NIL."
  (and (%addr-kind-p a1 :line)
       (>= (sed-addr-n1 a1) 1)
       (or (null a2)
           (and (%addr-kind-p a2 :line) (>= (sed-addr-n1 a2) 1)))))

(defun %fast-head-tail (c0 c1 quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, for the two commands C0 and
C1 of `-n '1p;$p''.  NIL if they are not that."
  (when quiet-p
    (let ((a0 (sed-cmd-addr1 c0))
          (a1 (sed-cmd-addr1 c1)))
      (when (and (char= (sed-cmd-op c0) #\p) (char= (sed-cmd-op c1) #\p)
                 (not (sed-cmd-negated c0)) (not (sed-cmd-negated c1))
                 (null (sed-cmd-addr2 c0)) (null (sed-cmd-addr2 c1))
                 (%addr-kind-p a0 :line) (= (sed-addr-n1 a0) 1)
                 (%addr-kind-p a1 :last))
        (list nil :head-tail t)))))

(defun %head-delete-count (cmd)
  "The number of lines that CMD, `1d' or `1,Nd', deletes from the start, or
NIL if it is not one of them."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (char= op #\d) (not neg)
               (%addr-kind-p a1 :line) (= (sed-addr-n1 a1) 1)
               (or (null a2) (%addr-kind-p a2 :line)))
      (if a2 (max 1 (sed-addr-n1 a2)) 1))))

(defun %tail-delete-p (cmd)
  "True if CMD is `$d'."
  (%with-cmd (op a1 a2 neg) cmd
    (and (char= op #\d) (not neg) (null a2) (%addr-kind-p a1 :last))))

(defun %fast-trim-pair (c0 c1 quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, for the two commands C0 and
C1 that delete lines at the start and at the end, in either order.  NIL if
they are not that."
  (unless quiet-p
    (let ((h0 (%head-delete-count c0))
          (h1 (%head-delete-count c1)))
      (cond ((and h0 (%tail-delete-p c1))
             (list nil :trim-lines (cons h0 t)))
            ((and h1 (%tail-delete-p c0))
             (list nil :trim-lines (cons h1 t)))))))

(defun %fast-plain-subst (cmd quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is an s command
without an address.  NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (char= op #\s) (null a1) (null a2) (not neg))
      (let* ((spec (the subst-spec (sed-cmd-arg cmd)))
             (wpath (sspec-write-file spec)))
        (cond
          ((%plain-subst-p spec quiet-p)
           (list spec :subst spec))
          ((and (= (sspec-nth spec) 1)
                wpath (plusp (length (the string wpath)))
                (not (sspec-exec-p spec))
                (or quiet-p (not (sspec-print-p spec))))
           (list nil :subst-write spec))
          (t
           (%not-fast)))))))

(defun %fast-filter-write (cmd)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is `/RE/w file'.
NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (char= op #\w) (%addr-kind-p a1 :regex) (null a2)
               (plusp (length (the string (sed-cmd-arg cmd)))))
      (list nil :filter-write
            (list (sed-addr-regexp a1) neg (sed-cmd-arg cmd))))))

(defun %fast-regex-range-subst (cmd quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is `/RE1/,/RE2/s///'.
NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (char= op #\s)
               (%addr-kind-p a1 :regex) (%addr-kind-p a2 :regex))
      (let ((spec (the subst-spec (sed-cmd-arg cmd))))
        (if (%plain-subst-p spec quiet-p)
            (list nil :regex-range-subst
                  (list (sed-addr-regexp a1) (sed-addr-regexp a2) neg spec))
            (%not-fast))))))

(defun %fast-regex-range-filter (cmd quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is `/RE1/,/RE2/d', or
`/RE1/,/RE2/p' with -n.  NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (%addr-kind-p a1 :regex) (%addr-kind-p a2 :regex)
               (or (and (char= op #\d) (not quiet-p))
                   (and (char= op #\p) quiet-p)))
      (list nil :regex-range-filter
            (list (sed-addr-regexp a1) (sed-addr-regexp a2)
                  (if (char= op #\d) neg (not neg)))))))

(defun %fast-not-last-subst (cmd quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is `$!s///'.  NIL if
it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (not quiet-p) (char= op #\s) neg (%addr-kind-p a1 :last)
               (null a2))
      (let ((spec (the subst-spec (sed-cmd-arg cmd))))
        (if (and (= (sspec-nth spec) 1)
                 (not (sspec-print-p spec))
                 (null (sspec-write-file spec))
                 (not (sspec-exec-p spec)))
            (list nil :not-last-subst spec)
            (%not-fast))))))

(defun %fast-range-subst (cmd quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is `Ns///' or
`N,Ms///'.  NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (char= op #\s) (%line-range-p a1 a2) (not neg))
      (let ((spec (the subst-spec (sed-cmd-arg cmd))))
        (if (%plain-subst-p spec quiet-p)
            (list nil :range-subst
                  (list :start-line (sed-addr-n1 a1)
                        :end-line (%line-range-end a1 a2)
                        :spec spec))
            (%not-fast))))))

(defun %fast-filter (cmd quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is `/RE/d', or `/RE/p'
with -n.  NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (null a2) (%addr-kind-p a1 :regex)
               (or (and (char= op #\d) (not quiet-p))
                   (and (char= op #\p) quiet-p)))
      (list nil :filter
            (list :regexp (sed-addr-regexp a1)
                  :keep-matching-p (if (char= op #\d) neg (not neg)))))))

(defun %fast-translit (cmd quiet-p utf8)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is a `y///' without an
address.  NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (char= op #\y) (null a1) (null a2) (not neg) (not quiet-p))
      (let* ((yspec (the y-spec (sed-cmd-arg cmd)))
             (lut (yspec-lut yspec)))
        ;; The fast path reads many lines at once, so it must not change
        ;; the byte that ends a line, newline or with -z NUL.
        (if (and (or (yspec-byte-only-p yspec) (not utf8))
                 (= (aref lut 10) 10)
                 (= (aref lut 0) 0))
            (list nil :translit yspec)
            (%not-fast))))))

(defun %fast-head (cmd quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is `Np' or `N,Mp' with
-n.  NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and quiet-p (char= op #\p) (not neg) (%line-range-p a1 a2))
      (list nil :head (cons (sed-addr-n1 a1) (%line-range-end a1 a2))))))

(defun %fast-tail (cmd quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is `$p' with -n, or
`$!d'.  NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (%addr-kind-p a1 :last) (null a2)
               (or (and quiet-p (char= op #\p) (not neg))
                   (and (not quiet-p) (char= op #\d) neg)))
      (list nil :tail t))))

(defun %fast-trim-lines (cmd quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is `1d', `1,Nd' or
`$d'.  NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (not quiet-p) (char= op #\d) (not neg))
      (cond
        ((and (%addr-kind-p a1 :line) (= (sed-addr-n1 a1) 1)
              (or (null a2) (%addr-kind-p a2 :line)))
         (list nil :trim-lines
               (cons (if a2 (max 1 (sed-addr-n1 a2)) 1) nil)))
        ((and (%addr-kind-p a1 :last) (null a2))
         (list nil :trim-lines (cons 0 t)))))))

(defun %fast-quit (cmd)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is `Nq', `NQ', `/RE/q'
or `/RE/Q'.  NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (member op '(#\q #\Q)) (not neg) a1 (null a2))
      (cond
        ((and (eq (sed-addr-kind a1) :line) (plusp (sed-addr-n1 a1)))
         (list nil :quit-line
               (list (if (char= op #\Q)
                         (1- (sed-addr-n1 a1))
                         (sed-addr-n1 a1))
                     (char= op #\Q)
                     (sed-cmd-exit-code cmd))))
        ((eq (sed-addr-kind a1) :regex)
         (list nil :quit-regex
               (list (sed-addr-regexp a1) (char= op #\Q)
                     (sed-cmd-exit-code cmd))))))))

(defun %fast-step (cmd quiet-p)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, if CMD is `-n start~step p'
or `start~step F'.  NIL if it is not."
  (%with-cmd (op a1 a2 neg) cmd
    (when (and (not neg) (null a2) (%addr-kind-p a1 :step)
               (plusp (sed-addr-n2 a1)))
      (let ((data (cons (sed-addr-n1 a1) (sed-addr-n2 a1))))
        (cond
          ((and quiet-p (char= op #\p))
           (list nil :step-print data))
          ((char= op #\F)
           (list nil :step-filename data)))))))

(defun %fast-one-command (cmd quiet-p utf8)
  "The values of %ANALYZE-FAST-PROGRAM, as a list, for the program of the one
command CMD."
  (or (%fast-plain-subst cmd quiet-p)
      (%fast-filter-write cmd)
      (%fast-regex-range-subst cmd quiet-p)
      (%fast-regex-range-filter cmd quiet-p)
      (%fast-not-last-subst cmd quiet-p)
      (%fast-range-subst cmd quiet-p)
      (%fast-filter cmd quiet-p)
      (%fast-translit cmd quiet-p utf8)
      (%fast-head cmd quiet-p)
      (%fast-tail cmd quiet-p)
      (%fast-trim-lines cmd quiet-p)
      (%fast-quit cmd)
      (%fast-step cmd quiet-p)
      (%not-fast)))

(defun %analyze-fast-program (cmds quiet-p utf8)
  "Classify the commands CMDS, a vector, of a script that is run with -n if
QUIET-P, and with UTF8 for a UTF-8 locale.  Return the fast substitution, the
kind of fast kernel that runs the script, or NIL, and the data of the kernel."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (values-list
   (case (length cmds)
     (1 (%fast-one-command (svref cmds 0) quiet-p utf8))
     (2 (or (%fast-head-tail (svref cmds 0) (svref cmds 1) quiet-p)
            (%fast-trim-pair (svref cmds 0) (svref cmds 1) quiet-p)
            (%not-fast)))
     (t (%not-fast)))))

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
    (let ((str (coerce out 'simple-string)))
      (if (sr-utf8 sr)
          (to-octets str)
          (string-bytes str)))))

(defstruct (script-parse (:conc-name cp-) (:copier nil))
  "What is known while a script is compiled: the reader SR, the commands and
labels so far, the indices of the blocks that are open, whether -n is on,
the default length of `l', and the addresses and `!' of the command that
is being read."
  (sr (make-script-reader) :type script-reader)
  (cmds (make-array 16 :adjustable t :fill-pointer 0)
   :type (and (vector t) (not simple-array)))
  (labels (make-hash-table :test 'equal) :type hash-table)
  (blocks nil :type list)
  (quiet-p nil)
  (line-length 70)
  (addr1 nil :type (or null sed-addr))
  (addr2 nil :type (or null sed-addr))
  (negated nil :type boolean))

(defun %cp-push (cp op &rest slots)
  "Add the command OP, with the addresses of CP and the slots SLOTS, which are
keyword arguments of MAKE-SED-CMD, to the commands of CP."
  (declare (type script-parse cp))
  (vector-push-extend (apply #'make-sed-cmd
                             :addr1 (cp-addr1 cp) :addr2 (cp-addr2 cp)
                             :negated (cp-negated cp) :op op slots)
                      (cp-cmds cp)))

(defun %read-addr2 (sr)
  "Read the address after the comma of a range from the script SR."
  (or (sr-read-addr2 sr)
      (%sr-error sr "unexpected ','" 1)))

(defun %check-line-zero (sr addr1 addr2)
  "Signal an error if the addresses ADDR1 and ADDR2 of a command of the script
SR use the line 0 where it is not allowed: only in `0,/RE/' without -posix."
  (when (and addr1 (eq (sed-addr-kind addr1) :line)
             (zerop (sed-addr-n1 addr1))
             (or (sr-posix sr) (null addr2)
                 (not (eq (sed-addr-kind addr2) :regex))))
    (%sr-error sr "invalid usage of line address 0" 1)))

(defun %read-negation (sr)
  "Read the `!'s of a command from the script SR.  Return true if there was
one."
  (loop with negated = nil
        while (eql (sr-peek sr) #\!)
        do (when negated
             (%sr-error sr "multiple '!'s" 1))
           (setf negated t)
           (incf (sr-pos sr))
           (sr-skip-hspaces sr)
        finally (return negated)))

(defun %read-addresses (cp)
  "Read the addresses and the `!' before a command of the script of CP into
CP."
  (let* ((sr (cp-sr cp))
         (addr1 (sr-read-address sr))
         (addr2 nil))
    (sr-skip-hspaces sr)
    (when (and addr1 (eql (sr-peek sr) #\,))
      (incf (sr-pos sr))
      (setf addr2 (%read-addr2 sr)))
    (%check-line-zero sr addr1 addr2)
    (sr-skip-hspaces sr)
    (setf (cp-addr1 cp) addr1
          (cp-addr2 cp) addr2
          (cp-negated cp) (%read-negation sr))))

(defun %parse-block-open (cp)
  "Add a `{' command to CP."
  (push (%cp-push cp #\{ :arg 0) (cp-blocks cp)))

(defun %parse-block-close (cp)
  "Read a `}' of the script of CP, and give the block it closes its end."
  (let ((sr (cp-sr cp)))
    (when (or (cp-addr1 cp) (cp-addr2 cp) (cp-negated cp))
      (%sr-error sr "`}' does not accept addresses"))
    (unless (cp-blocks cp)
      (%sr-error sr "unexpected '}'"))
    (sr-end-of-command sr)
    (setf (sed-cmd-arg (aref (cp-cmds cp) (pop (cp-blocks cp))))
          (fill-pointer (cp-cmds cp)))))

(defun %parse-label-def (cp)
  "Read the name of a `:' label of the script of CP, and define it as the next
command."
  (let ((sr (cp-sr cp)))
    (when (or (cp-addr1 cp) (cp-addr2 cp) (cp-negated cp))
      (%sr-error sr "`:' does not accept addresses"))
    (let ((name (sr-read-label-arg sr)))
      (when (zerop (length name))
        (%sr-error sr "\":\" lacks a label"))
      (setf (gethash name (cp-labels cp)) (fill-pointer (cp-cmds cp))))))

(defun %parse-branch (cp op)
  "Read a `b', `t' or `T' command OP of the script of CP."
  (let ((sr (cp-sr cp)))
    (when (and (sr-posix sr) (char= op #\T))
      (%sr-error sr "`T' is a GNU extension"))
    (let ((name (sr-read-label-arg sr)))
      (%cp-push cp op :arg name :label name))))

(defun %parse-simple (cp op)
  "Read a command OP of the script of CP that has no argument."
  (let ((sr (cp-sr cp)))
    (when (and (sr-posix sr) (char= op #\z))
      (%sr-error sr "`z' is a GNU extension"))
    (sr-end-of-command sr)
    (%cp-push cp op)))

(defun %parse-quit (cp op)
  "Read a `q' or `Q' command OP of the script of CP, with its exit code."
  (let ((sr (cp-sr cp)))
    (when (and (sr-posix sr) (char= op #\Q))
      (%sr-error sr "`Q' is a GNU extension"))
    (sr-skip-hspaces sr)
    (let ((code (or (sr-read-uint sr) 0)))
      (when (and (sr-posix sr) (plusp code))
        (%sr-error sr "exit code on `q' is a GNU extension"))
      (sr-end-of-command sr)
      (%cp-push cp op :exit-code code))))

(defun %parse-file-command (cp op)
  "Read an `r', `R', `w' or `W' command OP of the script of CP, with its file
name."
  (let ((sr (cp-sr cp)))
    (%sr-check-sandbox sr)
    (when (and (sr-posix sr) (member op '(#\R #\W)))
      (%sr-error sr "R/W commands are GNU extensions"))
    (%cp-push cp op :arg (%sr-read-write-file sr))))

(defun %parse-list (cp)
  "Read an `l' command of the script of CP, with its line length."
  (let ((sr (cp-sr cp)))
    (sr-skip-hspaces sr)
    (let ((width (or (sr-read-uint sr) (cp-line-length cp))))
      (sr-end-of-command sr)
      (%cp-push cp #\l :exit-code width))))

(defun %parse-exec (cp)
  "Read an `e' command of the script of CP, with its shell command."
  (let ((sr (cp-sr cp)))
    (when (sr-posix sr)
      (%sr-error sr "`e' is a GNU extension"))
    (%sr-check-sandbox sr)
    (%cp-push cp #\e :arg (sr-read-e-arg sr))))

(defun %parse-version (cp)
  "Read a `v' command of the script of CP, and signal an error if it needs a
newer sed than this one.  The command is not kept."
  (let ((sr (cp-sr cp)))
    (when (sr-posix sr)
      (%sr-error sr "`v' is a GNU extension"))
    (when (or (cp-addr1 cp) (cp-addr2 cp) (cp-negated cp))
      (%sr-error sr "`v' does not accept addresses"))
    (sr-skip-hspaces sr)
    (let ((start (sr-pos sr)))
      (loop for c = (sr-peek sr)
            while (and c (not (member c '(#\Newline #\; #\} #\#))))
            do (incf (sr-pos sr)))
      (when (%version-greater-p
             (%parse-version-tuple (subseq (sr-text sr) start (sr-pos sr)))
             *sed-compat-version*)
        (%sr-error sr "expected newer version of sed")))))

(defun %parse-command (cp op)
  "Read the rest of the command OP of the script of CP."
  (let ((sr (cp-sr cp)))
    (case op
      (#\{ (%parse-block-open cp))
      (#\} (%parse-block-close cp))
      (#\: (%parse-label-def cp))
      ((#\b #\t #\T) (%parse-branch cp op))
      (#\s (vector-push-extend
            (sr-read-subst-cmd sr (cp-addr1 cp) (cp-addr2 cp) (cp-negated cp)
                               (cp-quiet-p cp))
            (cp-cmds cp)))
      (#\y (vector-push-extend
            (sr-read-y-cmd sr (cp-addr1 cp) (cp-addr2 cp) (cp-negated cp))
            (cp-cmds cp)))
      ((#\d #\D #\p #\P #\= #\n #\N #\h #\H #\g #\G #\x #\z)
       (%parse-simple cp op))
      ((#\q #\Q) (%parse-quit cp op))
      ((#\a #\i #\c) (%cp-push cp op :arg (sr-read-text-arg sr)))
      ((#\r #\R #\w #\W) (%parse-file-command cp op))
      (#\l (%parse-list cp))
      (#\e (%parse-exec cp))
      (#\F
       (when (sr-posix sr)
         (%sr-error sr "`F' is a GNU extension"))
       (sr-end-of-command sr)
       (%cp-push cp op))
      (#\v (%parse-version cp))
      (t (%sr-error sr (format nil "unknown command: '~c'" op))))))

(defun %parse-script (cp)
  "Read all the commands of the script of CP."
  (let ((sr (cp-sr cp)))
    (loop do (sr-skip-ws-and-semis sr)
          while (< (sr-pos sr) (sr-len sr))
          do (%read-addresses cp)
             (%parse-command cp (or (sr-next sr)
                                    (%sr-error sr "missing command"))))))

(defun %call-locating-errors (segments sr thunk)
  "Call THUNK, and give the script errors it signals, and the regexp errors
as script errors, a location in the SEGMENTS of the script read by SR."
  (declare (type function thunk))
  (handler-bind
      ((sed-script-error
         (lambda (e)
           (unless (sed-script-error-location e)
             (setf (sed-script-error-location e)
                   (script-location
                    segments
                    (if (equal (sed-script-error-message e)
                               "no previous regular expression")
                        0
                        (sr-pos sr)))))))
       (invalid-regexp
         (lambda (e)
           (error 'sed-script-error
                  :message (%regexp-message (invalid-regexp-message e))
                  :location (script-location segments (sr-pos sr))))))
    (funcall thunk)))

(defun %resolve-labels (cmd-vec labels)
  "Give the `b', `t' and `T' commands in CMD-VEC the index of the command that
their label names in the hash table LABELS, or the end of the program if
they have none."
  (declare (type simple-vector cmd-vec)
           (type hash-table labels))
  (loop for cmd across cmd-vec
        when (member (sed-cmd-op cmd) '(#\b #\t #\T))
          do (let ((name (sed-cmd-arg cmd)))
               (setf (sed-cmd-arg cmd)
                     (if (zerop (length (the string name)))
                         (length cmd-vec)
                         (or (gethash name labels)
                             (error 'sed-script-error
                                    :message (format nil "can't find label ~
                                                          for jump to '~a'"
                                                     name)
                                    :status +exit-fatal+)))))))

(defun %finish-program (cp dialect utf8 line-delim)
  "Make the program of the commands read into CP.  DIALECT, UTF8 and
LINE-DELIM are those of COMPILE-SED-PROGRAM."
  (let ((cmd-vec (coerce (cp-cmds cp) 'simple-vector))
        (sr (cp-sr cp))
        (labels (cp-labels cp)))
    (when (cp-blocks cp)
      (error 'sed-script-error :message "unmatched '{'"
                               :location "-e expression #1, char 0"))
    (%resolve-labels cmd-vec labels)
    (multiple-value-bind (fast-subst fast-kind fast-data)
        (%analyze-fast-program cmd-vec (cp-quiet-p cp) utf8)
      (make-sed-program
       :commands cmd-vec
       :fast-subst fast-subst
       :fast-kind fast-kind
       :fast-data fast-data
       :quiet-p (and (cp-quiet-p cp) t)
       :dialect dialect
       :posix (and (sr-posix sr) t)
       :utf8 (and utf8 t)
       :line-delim line-delim
       :line-length (cp-line-length cp)
       :labels (loop for name being the hash-keys of labels
                       using (hash-value index)
                     collect (cons index name))
       :need-last-line-p (sr-need-last-line-p sr)))))

(defun compile-sed-program (sources &key (dialect :bre) posix quiet
                                         (line-length 70) (utf8 t)
                                         sandbox (line-delim 10))
  "Compile SOURCES, a string or a list of (:expr . string) and (:file . path),
into a SED-PROGRAM.  DIALECT is :BRE or :ERE, POSIX turns off the GNU
extensions, QUIET is the same as -n, LINE-LENGTH is the default of `l', UTF8
says whether the locale is UTF-8, SANDBOX turns off the commands that touch
files or run programs, and LINE-DELIM is the byte that ends a line."
  ;; Script parser manipulates dynamic AST/command vectors.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (text segments)
      (if (stringp sources)
          (values sources nil)
          (combine-script-sources sources utf8))
    (let* ((sr (make-script-reader :text (coerce text 'simple-string)
                                   :len (length text)
                                   :dialect dialect :posix posix :utf8 utf8
                                   :sandbox sandbox :line-delim line-delim))
           (cp (make-script-parse
                :sr sr
                :quiet-p (or quiet
                             (and (>= (length text) 2)
                                  (char= (char text 0) #\#)
                                  (char= (char text 1) #\n)))
                :line-length line-length)))
      (%call-locating-errors segments sr (lambda () (%parse-script cp)))
      (%finish-program cp dialect utf8 line-delim))))
;;; script.cl ends here

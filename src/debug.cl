;;; debug.cl --- what sed --debug prints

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

;; The text GNU sed prints with --debug: the canonical program first, then
;; the input line for each cycle, the pattern space, each command visited and
;; the changed buffers. The cycle VM in script.cl calls these when its
;; DEBUG argument is not NIL.

;;; Code:

(in-package :sed.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline debug-bytes-string))
(defun debug-bytes-string (bytes)
  "BYTES, a UB8-VECTOR, as a string."
  (sb-ext:octets-to-string bytes
                           :external-format '(:utf-8 :replacement #\?)))

(defun debug-regex-char (ch out)
  "Write the character CH of a regexp to the stream OUT as GNU sed shows it."
  (declare (type character ch))
  (case (char-code ch)
    (7 (write-string "\\a" out))
    (9 (write-string "\\t" out))
    (10 (write-string "\\n" out))
    (11 (write-string "\\v" out))
    (12 (write-string "\\f" out))
    (13 (write-string "\\r" out))
    (92 (write-string "\\\\" out))
    (47 (write-string "\\/" out))
    (t (if (or (< (char-code ch) 32) (= (char-code ch) 127))
           (format out "\\o~3,'0o" (char-code ch))
           (write-char ch out)))))

(defun debug-regex-text (pattern)
  "PATTERN as GNU sed shows a regexp: backslashes doubled, slash and control
characters escaped."
  (with-output-to-string (out)
    (loop for ch across pattern
          do (debug-regex-char ch out))))

(defun debug-address-text (addr)
  "ADDR the way GNU sed shows an address."
  (ecase (sed-addr-kind addr)
    (:line (format nil "~d" (sed-addr-n1 addr)))
    (:last "$")
    (:step (format nil "~d~~~d" (sed-addr-n1 addr) (sed-addr-n2 addr)))
    (:rel-offset (format nil "+~d" (sed-addr-n1 addr)))
    (:rel-step (format nil "~~~d" (sed-addr-n1 addr)))
    (:regex (let ((re (sed-addr-regexp addr)))
              (format nil "/~a/~:[~;I~]~:[~;M~]"
                      (debug-regex-text (re-pattern re))
                      (re-case-fold re)
                      (re-multiline re))))))

(defun debug-replacement-text (spec)
  "The replacement of the s command with SPEC, as written."
  (if (not (sspec-dynamic-rep-p spec))
      (debug-bytes-string (sspec-rep-bytes spec))
      (with-output-to-string (out)
        (loop for op across (sspec-rep-ops spec)
              do (etypecase op
                   (fixnum (if (zerop op)
                               (write-char #\& out)
                               (format out "\\~d" op)))
                   (keyword (write-string
                             (ecase op
                               (:case-upper "\\U")
                               (:case-lower "\\L")
                               (:case-next-upper "\\u")
                               (:case-next-lower "\\l")
                               (:case-end "\\E"))
                             out))
                   (vector (write-string (debug-bytes-string op) out)))))))

(defun debug-subst-text (spec)
  "The s command with SPEC, as GNU sed shows it."
  (let ((re (sspec-regexp spec)))
    (format nil "s/~a/~a/~:[~;i~]~:[~;m~]~:[~;g~]~:[~;e~]~:[~;p~]~[~:;~:*~d~]~@[w~a~]"
            (if re
                (debug-regex-text (re-pattern re))
                (debug-regex-text (debug-bytes-string (sspec-literal spec))))
            (debug-replacement-text spec)
            (and re (re-case-fold re))
            (and re (re-multiline re))
            (sspec-global-p spec)
            (sspec-exec-p spec)
            (sspec-print-p spec)
            (if (> (sspec-nth spec) 1) (sspec-nth spec) 0)
            (sspec-write-file spec))))

(defun debug-translit-text (spec)
  "The y command with SPEC, as GNU sed shows it."
  (let ((pairs (if (yspec-byte-only-p spec)
                   (loop for b from 0 below 256
                         unless (= b (aref (yspec-lut spec) b))
                           collect (cons b (aref (yspec-lut spec) b)))
                   (sort (loop for k being the hash-keys of (yspec-map-table spec)
                                 using (hash-value v)
                               unless (= k v) collect (cons k v))
                         #'< :key #'car))))
    (format nil "y/~{~c~}/~{~c~}/"
            (mapcar (lambda (p) (code-char (car p))) pairs)
            (mapcar (lambda (p) (code-char (cdr p))) pairs))))

(defun debug-command-body (program cmd)
  "The command letter of CMD of PROGRAM with its arguments, as GNU sed shows."
  (let ((op (sed-cmd-op cmd))
        (arg (sed-cmd-arg cmd)))
    (case op
      (#\s (debug-subst-text arg))
      (#\y (debug-translit-text arg))
      ((#\q #\Q)
       (format nil "~c~:[ ~d~;~*~]" op (zerop (sed-cmd-exit-code cmd))
               (sed-cmd-exit-code cmd)))
      (#\l
       (format nil "l~:[ ~d~;~*~]"
               (= (sed-cmd-exit-code cmd) (sed-program-line-length program))
               (sed-cmd-exit-code cmd)))
      ((#\b #\t #\T)
       (format nil "~c~@[ ~a~]" op
               (and (plusp (length (sed-cmd-label cmd))) (sed-cmd-label cmd))))
      ((#\a #\i #\c)
       (format nil "~c\\~a~%" op (debug-bytes-string arg)))
      ((#\r #\R) (format nil "~c ~a" op arg))
      ((#\w #\W) (format nil "~c~a" op arg))
      (#\e (format nil "e~@[ ~a~]" (and arg (debug-bytes-string arg))))
      (t (string op)))))

(defun debug-command-text (program cmd)
  "CMD of PROGRAM as GNU sed shows it, without indentation."
  (let ((a1 (sed-cmd-addr1 cmd))
        (a2 (sed-cmd-addr2 cmd)))
    (format nil "~@[~a~]~@[,~a~]~:[~;!~]~:[~; ~]~a"
            (and a1 (debug-address-text a1))
            (and a2 (debug-address-text a2))
            (sed-cmd-negated cmd)
            a1
            (debug-command-body program cmd))))

(defun debug-layout (program)
  "Return (VALUES DEPTHS CLOSERS LABELS) for the commands of PROGRAM.
DEPTHS holds the block depth of each command.  CLOSERS and LABELS are vectors
with one more element than there are commands: the depths of the blocks that
end, and the names of the labels that stand, before each command."
  (let* ((cmds (sed-program-commands program))
         (n (length cmds))
         (depths (make-array n :initial-element 0))
         (closers (make-array (1+ n) :initial-element nil))
         (labels (make-array (1+ n) :initial-element nil))
         (open nil))
    (dotimes (i (1+ n))
      (loop while (and open (<= (cdar open) i))
            do (push (caar open) (svref closers i))
               (pop open))
      (setf (svref closers i) (nreverse (svref closers i)))
      (when (< i n)
        (setf (svref depths i) (length open))
        (let ((cmd (svref cmds i)))
          (when (char= (sed-cmd-op cmd) #\{)
            (push (cons (length open) (sed-cmd-arg cmd)) open)))))
    (loop for (index . name) in (sed-program-labels program)
          do (setf (svref labels index) (append (svref labels index)
                                                (list name))))
    (values depths closers labels)))

(defun debug-program-text (program)
  "The text GNU sed prints for --debug before it reads any input."
  (multiple-value-bind (depths closers labels) (debug-layout program)
    (let ((cmds (sed-program-commands program)))
      (with-output-to-string (out)
        (write-line "SED PROGRAM:" out)
        (flet ((line (depth text)
                 (format out "  ~a~a~%"
                         (make-string (* 2 depth) :initial-element #\Space)
                         text)))
          (dotimes (i (1+ (length cmds)))
            (dolist (d (svref closers i))
              (line d "}"))
            (dolist (name (svref labels i))
              (line (if (< i (length cmds)) (svref depths i) 0)
                    (format nil ":~a" name)))
            (when (< i (length cmds))
              (line (svref depths i)
                    (debug-command-text program (svref cmds i))))))))))

(defstruct (debug-state (:conc-name dbg-) (:copier nil))
  "What the cycle VM needs to trace a run of PROGRAM."
  (program nil)
  (depths nil)
  (closers nil)
  (labels nil)
  (depth 0 :type fixnum))

(defun make-debug-state-for (program)
  "Tracing state for a run of PROGRAM."
  (multiple-value-bind (depths closers labels) (debug-layout program)
    (make-debug-state :program program :depths depths
                      :closers closers :labels labels)))

(declaim (inline debug-emit))
(defun debug-emit (slab string)
  "Append STRING to SLAB as UTF-8."
  (slab-append-u8 slab (sb-ext:string-to-octets string :external-format :utf-8)))

(declaim (inline %swar-printable-no-bs-p))
(defun %swar-printable-no-bs-p (w)
  "True iff every byte in little-endian 64-bit word W is in 32..126 and /= 92 (`\\')."
  (declare (type (unsigned-byte 64) w)
           (optimize (speed 3) (safety 0)))
  (let* ((bs-xor (logxor w #x5c5c5c5c5c5c5c5c))
         (has-bs (logand (logand #xffffffffffffffff (- bs-xor #x0101010101010101))
                         (lognot bs-xor)
                         #x8080808080808080)))
    (declare (type (unsigned-byte 64) bs-xor has-bs))
    (and (zerop (logand w #x8080808080808080))
         (zerop (logand (logand #xffffffffffffffff (+ w #x0101010101010101))
                        #x8080808080808080))
         (= (logand (logand #xffffffffffffffff
                            (+ (logand w #x6060606060606060)
                               #x6060606060606060))
                    #x8080808080808080)
            #x8080808080808080)
         (zerop has-bs))))

(defun debug-escaped (buf start end)
  "The bytes BUF[START,END) the way --debug shows a buffer."
  (declare (type ub8-vector buf)
           (type fixnum start end)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((out (make-array (- end start) :element-type '(unsigned-byte 8)
                                       :adjustable t :fill-pointer 0)))
    (flet ((put (string)
             (loop for ch across string
                   do (vector-push-extend (char-code ch) out))))
      (sb-sys:with-pinned-objects (buf)
        (let ((sap (sb-sys:vector-sap buf))
              (i start))
          (declare (type fixnum i))
          (loop while (< i end)
                do (cond
                     ((and (<= (+ i 8) end)
                           (%swar-printable-no-bs-p (sb-sys:sap-ref-64 sap i)))
                      (dotimes (k 8)
                        (vector-push-extend (sb-sys:sap-ref-8 sap (+ i k)) out))
                      (incf i 8))
                     (t
                      (let ((b (sb-sys:sap-ref-8 sap i)))
                        (declare (type (unsigned-byte 8) b))
                        (case b
                          (10 (put "\\n") (incf i))
                          (92 (put "\\\\") (incf i))
                          (9  (put "\\t") (incf i))
                          (12 (put "\\f") (incf i))
                          (11 (put "\\v") (incf i))
                          (7  (put "\\a") (incf i))
                          (13 (put "\\r") (incf i))
                          (8  (put "\\b") (incf i))
                          (t
                           (cond
                             ((<= 32 b 126)
                              (vector-push-extend b out)
                              (incf i))
                             ((< b 128)
                              (put (format nil "\\o~3,'0o" b))
                              (incf i))
                             (t
                              (multiple-value-bind (cp next-i)
                                  (utf8-decode-sap sap i end)
                                (declare (type fixnum cp next-i))
                                (if (and (>= cp 0) (> next-i (1+ i)))
                                    (loop for k of-type fixnum from i below next-i
                                          do (vector-push-extend
                                              (sb-sys:sap-ref-8 sap k) out))
                                    (put (format nil "\\o~3,'0o" b)))
                                (setf i (if (> next-i i) next-i (1+ i)))))))))))))))
    (sb-ext:octets-to-string (coerce out 'ub8-vector)
                             :external-format '(:utf-8 :replacement #\?))))

(declaim (inline debug-buffer))
(defun debug-buffer (slab label buf start end)
  "Print the buffer BUF[START,END) after LABEL."
  (debug-emit slab (format nil "~a~a~%" label (debug-escaped buf start end))))

(declaim (inline debug-input))
(defun debug-input (slab filename line-no)
  "Print which input line starts the cycle."
  (debug-emit slab (format nil "INPUT:   '~a' line ~d~%"
                           (if (string= filename "-") "STDIN" filename)
                           line-no)))

(declaim (inline debug-indent))
(defun debug-indent (state)
  "The indentation GNU sed shows before the next command traced."
  (make-string (* 2 (dbg-depth state)) :initial-element #\Space))

(defun debug-arrive (slab state pc)
  "Print the blocks that end and the labels that stand before command PC.
Like GNU sed, the depth is kept across cycles: a block left by d or q
without reaching its closing brace leaves later lines indented."
  (dolist (d (svref (dbg-closers state) pc))
    (declare (ignore d))
    (setf (dbg-depth state) (max 0 (1- (dbg-depth state))))
    (debug-emit slab (format nil "COMMAND: ~a}~%" (debug-indent state))))
  (dolist (name (svref (dbg-labels state) pc))
    (debug-emit slab (format nil "COMMAND: ~a:~a~%" (debug-indent state) name))))

(defun debug-visit (slab state pc cmd)
  "Print the command CMD at PC as the VM comes to it."
  (debug-arrive slab state pc)
  (debug-emit slab
              (format nil "COMMAND: ~a~a~%" (debug-indent state)
                      (debug-command-text (dbg-program state) cmd)))
  (when (char= (sed-cmd-op cmd) #\{)
    (incf (dbg-depth state))))

(defun debug-registers (slab regs groups buf)
  "Print the registers REGS of the last match in BUF, GROUPS groups and all."
  (debug-emit slab (format nil "MATCHED REGEX REGISTERS~%"))
  (dotimes (i (1+ groups))
    (let ((s (aref regs (* 2 i)))
          (e (aref regs (1+ (* 2 i)))))
      (when (>= s 0)
        (debug-emit slab (format nil "  regex[~d] = ~d-~d '~a'~%" i s e
                                 (sb-ext:octets-to-string
                                  buf :start s :end e
                                      :external-format '(:utf-8 :replacement #\?))))))))

(defun debug-after (slab op pat-buf pat-start pat-end hold-buf hold-len)
  "Print what the command OP changed."
  (case op
    ((#\s #\y #\n #\N #\G #\z #\D)
     (debug-buffer slab "PATTERN: " pat-buf pat-start pat-end))
    (#\x
     (debug-buffer slab "PATTERN: " pat-buf pat-start pat-end)
     (debug-buffer slab "HOLD:    " hold-buf 0 hold-len))
    ((#\g #\h #\H)
     (debug-buffer slab "HOLD:    " hold-buf 0 hold-len))))

(defun debug-start (program fd)
  "Make PROGRAM trace its runs, and print the program on FD first."
  (setf (sed-program-debug program) t
        (sed-program-fast-kind program) nil
        (sed-program-fast-data program) nil
        (sed-program-fast-subst program) nil)
  (let ((bytes (sb-ext:string-to-octets (debug-program-text program)
                                        :external-format :utf-8)))
    (sb-sys:with-pinned-objects (bytes)
      (full-write fd (sb-sys:vector-sap bytes) (length bytes)))))

;;; debug.cl ends here

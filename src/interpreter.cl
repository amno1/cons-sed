;;; interpreter.cl --- the general sed cycle interpreter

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

;; Runs a `sed-program' over a buffer of lines, one cycle for each line:
;; `interpret-program' reads a line into the pattern space, runs the commands
;; on it and writes the output to a slab.  Scripts that `script.cl' finds a
;; fast path for do not come here.

;;; Code:

(in-package :sed.api)

(declaim (optimize (speed 3) (safety 1)))

(defun %addr-matches-p (addr line-no last-line-p pat-sap pat-len regs)
  (declare (type fixnum line-no pat-len)
           (type sb-sys:system-area-pointer pat-sap)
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
     (not (null (search-sap (sed-addr-regexp addr)
                            pat-sap 0 pat-len 0 pat-len pat-len regs))))))

(declaim (inline %range-end-hit-p))
(defun %range-end-hit-p (a2 pc end-line-vec line-no last-line-p pat-sap pat-len
                         regs)
  "True if the line LINE-NO ends the open range of the command at PC, whose end
address is A2."
  (declare (type fixnum pc line-no pat-len)
           (type fixnum-vector end-line-vec regs)
           (type sb-sys:system-area-pointer pat-sap))
  (ecase (sed-addr-kind a2)
    (:rel-offset (>= line-no (aref end-line-vec pc)))
    (:rel-step (and (>= line-no (aref end-line-vec pc))
                    (zerop (mod line-no (sed-addr-n1 a2)))))
    ((:line :last :step :regex)
     (or (%addr-matches-p a2 line-no last-line-p pat-sap pat-len regs)
         (and (eq (sed-addr-kind a2) :line)
              (>= line-no (sed-addr-n1 a2)))))))

(declaim (inline %in-open-range-p))
(defun %in-open-range-p (a1 a2 pc in-range-vec end-line-vec line-no
                         last-line-p pat-sap pat-len regs)
  "True if the line LINE-NO is in the range of A1 and A2 that is open at the
command PC.  Close the range if the line ends it."
  (declare (type fixnum pc line-no pat-len)
           (type simple-vector in-range-vec)
           (type fixnum-vector end-line-vec regs)
           (type sb-sys:system-area-pointer pat-sap))
  (when (%range-end-hit-p a2 pc end-line-vec line-no last-line-p pat-sap
                          pat-len regs)
    (setf (svref in-range-vec pc)
          (if (eq (sed-addr-kind a1) :line) :closed nil)))
  ;; A line number end that n or N stepped over ends the range without this
  ;; line being in it.
  (not (and (eq (sed-addr-kind a2) :line)
            (> line-no (sed-addr-n1 a2)))))

(declaim (inline %range-begins-p))
(defun %range-begins-p (a1 pc in-range-vec line-no last-line-p pat-sap
                        pat-len regs)
  "True if the line LINE-NO begins the range that starts at A1, for the command
at PC."
  (declare (type fixnum pc line-no pat-len)
           (type simple-vector in-range-vec)
           (type fixnum-vector regs)
           (type sb-sys:system-area-pointer pat-sap))
  ;; GNU sed: a range that starts at a line number also starts later, when
  ;; that line was read by n or N, but only once.
  (if (and (eq (sed-addr-kind a1) :line)
           (plusp (sed-addr-n1 a1)))
      (and (not (eq (svref in-range-vec pc) :closed))
           (>= line-no (sed-addr-n1 a1)))
      (%addr-matches-p a1 line-no last-line-p pat-sap pat-len regs)))

(declaim (inline %open-range))
(defun %open-range (a1 a2 pc in-range-vec end-line-vec line-no)
  "Open the range of A1 and A2 for the command at PC, as the line LINE-NO
begins it, or close it again at once if that line is the only one in it."
  (declare (type fixnum pc line-no)
           (type simple-vector in-range-vec)
           (type fixnum-vector end-line-vec))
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
    (setf (svref in-range-vec pc) :closed)))

(defun %cmd-active-p (cmd pc in-range-vec end-line-vec line-no last-line-p
                      pat-sap pat-len regs)
  "True if the command CMD at PC applies to the line LINE-NO, which is the last
if LAST-LINE-P.  The pattern space is PAT-SAP[0..PAT-LEN).  IN-RANGE-VEC and
END-LINE-VEC hold the state of the ranges of all commands."
  (declare (type sed-cmd cmd)
           (type fixnum pc line-no pat-len)
           (type simple-vector in-range-vec)
           (type fixnum-vector end-line-vec)
           (type sb-sys:system-area-pointer pat-sap)
           (type fixnum-vector regs))
  (let* ((a1 (sed-cmd-addr1 cmd))
         (a2 (sed-cmd-addr2 cmd))
         (raw (cond
                ((null a1) t)
                ((null a2)
                 (%addr-matches-p a1 line-no last-line-p pat-sap pat-len regs))
                ((eq (svref in-range-vec pc) t)
                 (%in-open-range-p a1 a2 pc in-range-vec end-line-vec line-no
                                   last-line-p pat-sap pat-len regs))
                ((%range-begins-p a1 pc in-range-vec line-no last-line-p
                                  pat-sap pat-len regs)
                 (%open-range a1 a2 pc in-range-vec end-line-vec line-no)
                 t))))
    (if (sed-cmd-negated cmd) (not raw) raw)))
(defun %advance-empty-pos (sap pos pat-len utf8)
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum pos pat-len))
  (if (>= pos pat-len)
      (1+ pat-len)
      (if (and utf8 (>= (sb-sys:sap-ref-8 sap pos) 128))
          (nth-value 1 (utf8-decode-sap sap pos pat-len))
          (1+ pos))))

(declaim (inline %subst-slab))
(defun %subst-slab (work-slab pat-len)
  "The buffer to build a substitution in: WORK-SLAB, emptied, or a new one that
has room for PAT-LEN bytes."
  (declare (type fixnum pat-len))
  (if work-slab
      (slab-reset work-slab)
      (make-out-slab :buf (make-array (max 64 pat-len)
                                      :element-type '(unsigned-byte 8)))))

(declaim (inline %add-substitution))
(defun %add-substitution (out spec sap cursor hit regs utf8)
  "Add to OUT the bytes of SAP from CURSOR to the match at HIT, and then what
SPEC replaces the match with.  REGS holds the registers of the match."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer sap))
  (slab-append-sap out sap cursor hit)
  (if (sspec-dynamic-rep-p spec)
      (emit-replacement out sap (sspec-rep-ops spec) regs utf8)
      (slab-append-u8 out (sspec-rep-bytes spec))))

(defun %apply-subst (spec sap pat-len regs utf8
                     &optional work-slab first-regs)
  "Apply SUBST-SPEC to the bytes SAP[0..PAT-LEN).  Return (VALUES NEW-BUF
NEW-LEN T) with the result in a new buffer, or (VALUES NIL PAT-LEN NIL) when
nothing matched."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer sap)
           (type fixnum pat-len)
           (type fixnum-vector regs)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with regex-p = (sspec-regex-p spec)
        with re = (sspec-regexp spec)
        with literal = (sspec-literal spec)
        with lit-len of-type fixnum = (length literal)
        with rare-a of-type fixnum = (sspec-rare-a spec)
        with rare-b of-type fixnum = (sspec-rare-b spec)
        with case-fold = (sspec-case-fold spec)
        with lit-limit of-type fixnum = (if (= lit-len 1)
                                            pat-len
                                            (- (+ pat-len 1) lit-len))
        with global-p = (sspec-global-p spec)
        with nth = (sspec-nth spec)
        with out = (%subst-slab work-slab pat-len)
        with pos = 0
        with cursor = 0
        with occ = 0
        with matched-p = nil
        with min-next-pos = -1
        for hit = (if regex-p
                      (and (<= pos pat-len)
                           (search-sap re sap pos pat-len 0 pat-len pat-len regs))
                      (and (< pos lit-limit)
                           (let ((h (%find-literal-sap sap pos lit-limit literal lit-len
                                                       rare-a rare-b case-fold)))
                             (declare (type fixnum h))
                             (when (>= h 0)
                               (setf (aref regs 0) h
                                     (aref regs 1) (the fixnum (+ h lit-len)))
                               h))))
        do (unless hit
             (loop-finish))
           (when (and first-regs (< (aref (the fixnum-vector first-regs) 0) 0))
             (replace (the fixnum-vector first-regs) regs))
           (let ((m-end (aref regs 1)))
             (cond
               ((and (= m-end hit) (= hit min-next-pos))
                (if (< hit pat-len)
                    (setf pos (%advance-empty-pos sap hit pat-len utf8))
                    (loop-finish)))
               ((progn (incf occ)
                       (if global-p (>= occ nth) (= occ nth)))
                (setf matched-p t)
                (%add-substitution out spec sap cursor hit regs utf8)
                (setf cursor m-end)
                (unless global-p
                  (loop-finish))
                (cond ((/= m-end hit)
                       (setf min-next-pos m-end
                             pos m-end))
                      ((< m-end pat-len)
                       (let ((np (%advance-empty-pos sap m-end pat-len utf8)))
                         (slab-append-sap out sap m-end np)
                         (setf cursor np
                               pos np)))
                      (t
                       (loop-finish))))
               ((/= m-end hit)
                (setf pos m-end))
               ((< hit pat-len)
                (setf min-next-pos hit
                      pos (%advance-empty-pos sap hit pat-len utf8)))
               (t
                (loop-finish))))
        finally (return
                  (cond (matched-p
                         (slab-append-sap out sap cursor pat-len)
                         (values (slab-buf out) (slab-len out) t))
                        (t
                         (values nil pat-len nil))))))

(declaim (inline %y-in-place))
(defun %y-in-place (lut buf len)
  "Replace each byte of BUF[0..LEN) by its entry in the table LUT."
  (declare (type ub8-vector lut buf)
           (type fixnum len)
           (optimize (speed 3) (safety 0)))
  (let ((i 0))
    (declare (type fixnum i))
    #+#.(cl:if (cl:eq sb-c:*backend-byte-order* :little-endian) '(and) '(or))
    (when (<= 8 len)
      (sb-sys:with-pinned-objects (buf)
        (let ((sap (sb-sys:vector-sap buf)))
          (loop while (<= (+ i 8) len)
                do (setf (sb-sys:sap-ref-64 sap i)
                         (%swar-pack-u8-lut lut sap i))
                   (incf i 8)))))
    (loop while (< i len)
          do (setf (aref buf i) (aref lut (aref buf i)))
             (incf i))))

(declaim (inline %append-code-point))
(defun %append-code-point (slab code)
  "Add the UTF-8 bytes of the code point CODE to SLAB."
  (dolist (byte (code-to-utf8-bytes code t))
    (slab-append-byte slab byte)))

(declaim (inline %y-step))
(defun %y-step (out sap pos len lut table)
  "Transliterate the character that begins at POS in SAP[0..LEN), and add it to
OUT.  LUT maps the bytes below 128, and TABLE the other characters and the
bytes that LUT does not change the whole way.  Return where the next begins."
  (declare (type out-slab out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum pos len)
           (type ub8-vector lut)
           (type hash-table table)
           ;; a SAP is boxed to copy what is not changed
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((byte (sb-sys:sap-ref-8 sap pos)))
    (cond ((< byte 128)
           (if (or (/= (aref lut byte) byte) (gethash byte table))
               (%append-code-point out (or (gethash byte table) byte))
               (slab-append-byte out byte))
           (1+ pos))
          (t
           (multiple-value-bind (code next) (utf8-decode-sap sap pos len)
             (let ((mapped (gethash code table)))
               (if mapped
                   (%append-code-point out mapped)
                   (slab-append-sap out sap pos next)))
             next)))))

(declaim (inline %y-utf8))
(defun %y-utf8 (lut table buf len)
  "Transliterate the UTF-8 text BUF[0..LEN) into a new buffer.  LUT and TABLE
are as for %Y-STEP.  Return the buffer and its length."
  (declare (type ub8-vector lut buf)
           (type hash-table table)
           (type fixnum len))
  (let ((out (make-out-slab :buf (make-array (max 64 (* 2 len))
                                             :element-type '(unsigned-byte 8)))))
    (sb-sys:with-pinned-objects (buf)
      (loop with sap = (sb-sys:vector-sap buf)
            with pos of-type fixnum = 0
            while (< pos len)
            do (setf pos (%y-step out sap pos len lut table))))
    (values (slab-buf out) (slab-len out))))

(defun %apply-y-to-buf (y-arg pat-buf pat-len utf8)
  "Transliterate PAT-BUF[0..PAT-LEN) as the command y does, with the
specification Y-ARG.  UTF8 is true if the text is UTF-8.  Return the buffer and
its length, which are new if the text had to grow or shrink."
  (declare (type y-spec y-arg)
           (type ub8-vector pat-buf)
           (type fixnum pat-len))
  (cond ((or (yspec-byte-only-p y-arg) (not utf8))
         (%y-in-place (yspec-lut y-arg) pat-buf pat-len)
         (values pat-buf pat-len))
        (t
         (%y-utf8 (yspec-lut y-arg) (yspec-map-table y-arg) pat-buf pat-len))))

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

(declaim (inline %swar-l-plain-p))
(defun %swar-l-plain-p (w)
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
      (flet ((emit-one-byte (b)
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
        (let ((i 0))
          (declare (type fixnum i))
          (loop while (< i len)
                do (cond
                     ((and (<= (+ i 8) len)
                           (or (zerop width) (<= (+ col 8) (1- width))))
                      (slab-ensure slab 8)
                      (let ((dst (slab-buf slab))
                            (dpos (slab-len slab)))
                        (declare (type ub8-vector dst) (type fixnum dpos))
                        (sb-sys:with-pinned-objects (buf dst)
                          (let ((w (sb-sys:sap-ref-64 (sb-sys:vector-sap buf) i)))
                            (declare (type (unsigned-byte 64) w))
                            (cond
                              ((%swar-l-plain-p w)
                               (setf (sb-sys:sap-ref-64 (sb-sys:vector-sap dst) dpos) w
                                     (slab-len slab) (+ dpos 8))
                               (incf i 8)
                               (incf col 8))
                              (t
                               (emit-one-byte (aref buf i))
                               (incf i)))))))
                     (t
                      (emit-one-byte (aref buf i))
                      (incf i))))))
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

;;; The interpreter state.  The first part lives as long as the input does,
;;; across files that are not separate and across streaming chunks.  The
;;; second part is for one cycle, and the third is set up at each call of
;;; `interpret-program'.

(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
(defstruct (sed-vm-state (:conc-name vm-) (:copier nil))
  "The state of the interpreter: what the commands read and change."
  ;; Kept across files and chunks.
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
  (resume-queue nil)
  ;; The pattern space is PAT-BUF[PAT-START..PAT-END).  FIRST-DELIM is -2
  ;; when the offset of the first delimiter in it is not known, -1 when
  ;; there is none, and the offset otherwise.
  (pat-buf (make-array 65536 :element-type '(unsigned-byte 8)) :type ub8-vector)
  (pat-start 0 :type fixnum)
  (pat-end 0 :type fixnum)
  (pat-has-delim t :type boolean)
  (first-delim -1 :type fixnum)
  (has-more-delims nil)
  ;; When PAT-VIRTUAL-P, the pattern space is not in PAT-BUF: it is the
  ;; PAT-END bytes of the input at PAT-VSTART, and no byte was copied.
  (pat-virtual-p nil)
  (pat-vstart 0 :type fixnum)
  ;; The input, from POS, and what the cycle that runs has done so far.
  (pos 0 :type fixnum)
  (append-queue nil)
  (write-err nil)
  (pending-pc nil :type (or null fixnum))
  (pending-flag nil)
  (suppress-autoprint nil)
  (subst-since-branch nil)
  (dbg-quit nil)
  (released-to 0 :type fixnum)
  ;; The program and the input of this call.
  (cmds #() :type simple-vector)
  (ncmds 0 :type fixnum)
  (delim 10 :type (unsigned-byte 8))
  (quiet nil)
  (utf8 t)
  (posix nil)
  (regs (make-array 0 :element-type 'fixnum) :type fixnum-vector)
  (sap (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
  (len 0 :type fixnum)
  (out-slab nil)
  (subst-slab nil)
  (out-fd nil)
  (release-mmap-p nil)
  (last-file-p t)
  (persistent-p nil)
  (filename "-")
  (dbg nil)
  (dbg-regs (make-array 0 :element-type 'fixnum) :type fixnum-vector))
(declaim (sb-ext:unmuffle-conditions sb-ext:compiler-note))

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

(defmacro with-vm ((vm) &body body)
  "Run BODY with the slots of the state VM, a variable, as variables of the
same names.  The names are those of the slots without the prefix, except for
IN-RANGE-VEC, END-LINE-VEC, WFILES and RFILES."
  `(symbol-macrolet ((line-no (vm-line-no ,vm))
                     (hold-buf (vm-hold-buf ,vm))
                     (hold-len (vm-hold-len ,vm))
                     (in-range-vec (the simple-vector (vm-in-range ,vm)))
                     (end-line-vec (the fixnum-vector (vm-range-end-line ,vm)))
                     (wfiles (vm-write-files ,vm))
                     (rfiles (vm-read-files ,vm))
                     (exit-code (vm-exit-code ,vm))
                     (quit-p (vm-quit-p ,vm))
                     (pat-buf (vm-pat-buf ,vm))
                     (pat-start (vm-pat-start ,vm))
                     (pat-end (vm-pat-end ,vm))
                     (pat-has-delim (vm-pat-has-delim ,vm))
                     (first-delim (vm-first-delim ,vm))
                     (has-more-delims (vm-has-more-delims ,vm))
                     (pat-virtual-p (vm-pat-virtual-p ,vm))
                     (pat-vstart (vm-pat-vstart ,vm))
                     (pos (vm-pos ,vm))
                     (append-queue (vm-append-queue ,vm))
                     (write-err (vm-write-err ,vm))
                     (pending-pc (vm-pending-pc ,vm))
                     (pending-flag (vm-pending-flag ,vm))
                     (suppress-autoprint (vm-suppress-autoprint ,vm))
                     (subst-since-branch (vm-subst-since-branch ,vm))
                     (dbg-quit (vm-dbg-quit ,vm))
                     (released-to (vm-released-to ,vm))
                     (cmds (vm-cmds ,vm))
                     (ncmds (vm-ncmds ,vm))
                     (delim (vm-delim ,vm))
                     (quiet (vm-quiet ,vm))
                     (utf8 (vm-utf8 ,vm))
                     (posix (vm-posix ,vm))
                     (regs (vm-regs ,vm))
                     (sap (vm-sap ,vm))
                     (len (vm-len ,vm))
                     (out-slab (the out-slab (vm-out-slab ,vm)))
                     (subst-slab (vm-subst-slab ,vm))
                     (out-fd (vm-out-fd ,vm))
                     (release-mmap-p (vm-release-mmap-p ,vm))
                     (last-file-p (vm-last-file-p ,vm))
                     (persistent-p (vm-persistent-p ,vm))
                     (filename (vm-filename ,vm))
                     (dbg (vm-dbg ,vm))
                     (dbg-regs (vm-dbg-regs ,vm)))
     ,@body))

(declaim (inline %materialize-pat %emit-pat-range %normalize-pat %ensure-pat-fresh %read-next-line %set-pat-from
                 %find-first-delim %maybe-flush-slab %cmd-active-fast-p
                 %resume-saved-cycle %cmd-delete-first-line %cmd-next-line
                 %add-next-line %cmd-append-next-line %copy-pat-to-hold
                 %append-pat-to-hold %copy-hold-to-pat %append-hold-to-pat
                 %exchange-pat-and-hold %cmd-s %cmd-y %run-command %run-cycle))

(defun %materialize-pat-1 (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (let ((n pat-end))
      (declare (type fixnum n))
      (when (> n (length pat-buf))
        (setf pat-buf (make-array (max n (ash (length pat-buf) 1))
                                  :element-type '(unsigned-byte 8))))
      (when (plusp n)
        (sb-kernel:copy-ub8-from-system-area sap pat-vstart pat-buf 0 n))
      (setf pat-start 0
            pat-virtual-p nil))))

(defun %materialize-pat (vm)
  "Copy the pattern space out of the input, if it is still there.  Do this
before reading or changing PAT-BUF."
  (declare (type sed-vm-state vm))
  (when (vm-pat-virtual-p vm)
    (%materialize-pat-1 vm)))

(defun %emit-pat-range (vm start end delim-p)
  "Write PAT-BUF[START..END), or the same bytes of a pattern space that is
still in the input, to the output, and the delimiter when DELIM-P."
  (declare (type sed-vm-state vm)
           (type fixnum start end)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (cond
      (pat-virtual-p
       (slab-append-sap out-slab sap (+ pat-vstart start) (+ pat-vstart end))
       (when delim-p
         (slab-append-byte out-slab delim)))
      (t
       (%emit-pat-slice out-slab pat-buf start end delim-p delim)))))

(defun %normalize-pat (vm)
  "Shift active pattern slice to offset 0 when non-zero."
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (%materialize-pat vm)
    (when (plusp pat-start)
      (let ((n (- pat-end pat-start)))
        (declare (type fixnum n))
        (when (plusp n)
          (replace pat-buf pat-buf :start1 0 :start2 pat-start :end2 pat-end))
        (when (>= first-delim 0)
          (decf first-delim pat-start))
        (setf pat-start 0
              pat-end n)))))

(defun %ensure-pat-fresh (vm need)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (declare (type fixnum need))
    (setf pat-start 0)
    (when (> need (length pat-buf))
      (setf pat-buf (make-array (max need (ash (length pat-buf) 1))
                                :element-type '(unsigned-byte 8))))))

(defun %ensure-pat-append (vm extra)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (declare (type fixnum extra))
    (%materialize-pat vm)
    (when (> (+ pat-end extra) (length pat-buf))
      (%normalize-pat vm)
      (when (> (+ pat-end extra) (length pat-buf))
        (let ((new-buf (make-array (max (+ pat-end extra)
                                        (ash (length pat-buf) 1))
                                   :element-type '(unsigned-byte 8))))
          (when (plusp pat-end)
            (replace new-buf pat-buf :end2 pat-end))
          (setf pat-buf new-buf))))))

(defun %ensure-hold (vm need)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (declare (type fixnum need))
    (when (> need (length hold-buf))
      (let ((new-buf (make-array (max need (ash (length hold-buf) 1))
                                 :element-type '(unsigned-byte 8))))
        (when (plusp hold-len)
          (replace new-buf hold-buf :end2 hold-len))
        (setf hold-buf new-buf)))))

(defun %find-first-delim (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (if (>= first-delim -1)
        first-delim
        (let ((nl (progn
                    (%materialize-pat vm)
                    (simd-find-u8-ub8-forward pat-buf pat-start pat-end delim))))
          (declare (type fixnum nl))
          (setf first-delim nl)
          nl))))

(defun %cmd-active-fast-p (vm cmd pc)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (declare (type sed-cmd cmd) (type fixnum pc))
    (let ((a1 (sed-cmd-addr1 cmd)))
      (cond
        ((null a1)
         (not (sed-cmd-negated cmd)))
        ((and (null (sed-cmd-addr2 cmd))
              (eq (sed-addr-kind a1) :last))
         (let ((hit (and (>= pos len) last-file-p)))
           (if (sed-cmd-negated cmd) (not hit) hit)))
        (pat-virtual-p
         (%cmd-active-p cmd pc in-range-vec end-line-vec
                        line-no (and (>= pos len) last-file-p)
                        (sb-sys:sap+ sap pat-vstart) pat-end regs))
        (t
         (%normalize-pat vm)
         (sb-sys:with-pinned-objects (pat-buf)
           (%cmd-active-p cmd pc in-range-vec end-line-vec
                          line-no (and (>= pos len) last-file-p)
                          (sb-sys:vector-sap pat-buf) pat-end regs)))))))

(defun %get-write-stream (vm fname)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (or (gethash fname wfiles)
        (setf (gethash fname wfiles)
              (open fname :direction :output
                          :element-type '(unsigned-byte 8)
                          :if-exists :supersede
                          :if-does-not-exist :create)))))

(defun %write-slice-to-file (vm fname s e add-delim)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (declare (type fixnum s e))
    (%materialize-pat vm)
    (when (plusp (length (the string fname)))
      (let ((st (%get-write-stream vm fname)))
        (when (> e s)
          (write-sequence pat-buf st :start s :end e))
        (when add-delim
          (write-byte delim st))))))

(defun %get-read-stream (vm fname)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (multiple-value-bind (st found) (gethash fname rfiles)
      (if found
          st
          (setf (gethash fname rfiles)
                (and (plusp (length (the string fname)))
                     (ignore-errors
                       (open fname :direction :input
                                   :element-type '(unsigned-byte 8)
                                   :if-does-not-exist nil))))))))

(defun %read-next-line (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (when (>= pos len)
      (return-from %read-next-line nil))
    (let* ((nl (simd-find-u8-sap-forward sap pos len delim))
           (cend (if (< nl 0) len nl))
           (clen (- cend pos)))
      (declare (type fixnum nl cend clen))
      (incf line-no)
      ;; Leave the line where it is: the pattern space is a view of it until
      ;; a command needs a copy.
      (setf pat-vstart pos
            pat-virtual-p t
            pat-start 0
            pat-end clen
            pat-has-delim (>= nl 0)
            first-delim -1
            has-more-delims nil
            pos (if (< nl 0) len (1+ nl)))
      (when dbg
        (%materialize-pat vm))
      t)))

(defun %defer-cycle (vm at flag)
  "Keep the cycle for the next input when more follows."
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (declare (type fixnum at))
    (when (and persistent-p (not last-file-p))
      (%normalize-pat vm)
      (setf (vm-resume-pc vm) at
            (vm-resume-pat vm) (subseq pat-buf 0 pat-end)
            (vm-resume-flag vm) flag
            (vm-resume-queue vm) append-queue
            append-queue nil)
      t)))

(defun %flush-append-queue (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (when append-queue
      (dolist (item (nreverse append-queue))
        (let ((kind (car item))
              (bytes (cdr item)))
          (slab-append-u8 out-slab bytes)
          (when (eq kind :line)
            (slab-append-byte out-slab delim))))
      (setf append-queue nil))))

(defun %maybe-flush-slab (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (when (and out-fd (>= (slab-len out-slab) (* 2 1024 1024)))
      (sb-sys:with-pinned-objects ((slab-buf out-slab))
        (let ((werr (full-write out-fd
                                (sb-sys:vector-sap (slab-buf out-slab))
                                (slab-len out-slab))))
          (when werr
            (setf write-err werr quit-p t))))
      (setf (slab-len out-slab) 0)
      (when release-mmap-p
        (setf released-to
              (%release-mmap-prefix sap released-to
                                    (if pat-virtual-p pat-vstart pos)))))))

(defun %set-pat-from (vm src n)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    ;; Make the first N bytes of SRC the pattern space.
    (declare (type ub8-vector src) (type fixnum n))
    (%ensure-pat-fresh vm n)
    (when (plusp n)
      (replace pat-buf src :end2 n))
    (setf pat-end n
          pat-virtual-p nil
          first-delim -2
          has-more-delims t)))

(defun %exec-pattern-space (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (%materialize-pat vm)
    (let* ((cmd-bytes (subseq pat-buf pat-start pat-end))
           (out (%run-shell-command cmd-bytes))
           (olen (length out)))
      ;; GNU sed strips one trailing newline (or delim) from command stdout.
      (when (and (plusp olen) (= (aref out (1- olen)) delim))
        (decf olen))
      (%set-pat-from vm out olen))))

(defun %resume-saved-cycle (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    ;; Finish the cycle that n or N left at the end of the
    ;; last file.
    (let* ((saved (vm-resume-pat vm))
           (n (length saved)))
      (%set-pat-from vm saved n)
      (setf pat-has-delim t
            pending-pc (vm-resume-pc vm)
            pending-flag (vm-resume-flag vm)
            append-queue (vm-resume-queue vm)
            (vm-resume-pc vm) nil
            (vm-resume-pat vm) nil
            (vm-resume-queue vm) nil))))

(defun %cmd-delete-first-line (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (let ((nl (%find-first-delim vm)))
      (declare (type fixnum nl))
      (cond
        ((< nl 0)
         (setf suppress-autoprint t
               dbg-quit t)
         t)
        (t
         (setf pat-start (1+ nl)
               first-delim (if has-more-delims -2 -1))
         nil)))))

(defun %cmd-next-line (vm pc)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (declare (type fixnum pc))
    (when (and (>= pos len) (%defer-cycle vm pc subst-since-branch))
      (setf suppress-autoprint t
            dbg-quit t)
      (return-from %cmd-next-line t))
    (unless quiet
      (%emit-pat-range vm pat-start pat-end pat-has-delim))
    (%flush-append-queue vm)
    (unless (%read-next-line vm)
      (setf suppress-autoprint t)
      (return-from %cmd-next-line t))
    (setf subst-since-branch nil)
    nil))

(defun %add-next-line (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    ;; N: add the delimiter and the next line to the pattern space.
    (let* ((old-delim pat-has-delim)
           (nl (simd-find-u8-sap-forward sap pos len delim))
           (cend (if (< nl 0) len nl))
           (clen (- cend pos))
           (add-len (+ (if old-delim 1 0) clen)))
      (declare (type fixnum nl cend clen add-len))
      (incf line-no)
      (setf subst-since-branch nil)
      (%ensure-pat-append vm add-len)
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
              pos (if (< nl 0) len (1+ nl)))))))

(defun %cmd-append-next-line (vm pc)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (declare (type fixnum pc))
    (when (and (>= pos len) (%defer-cycle vm pc subst-since-branch))
      (setf suppress-autoprint t
            dbg-quit t)
      (return-from %cmd-append-next-line t))
    (when (>= pos len)
      ;; No next line: GNU sed prints the pattern space and
      ;; exits, unless POSIXLY_CORRECT asks it not to.
      (when dbg
        (debug-emit out-slab (format nil "END-OF-CYCLE:~%"))
        (setf dbg-quit t))
      (unless (or quiet posix)
        (%emit-pat-range vm pat-start pat-end pat-has-delim))
      (setf suppress-autoprint t)
      (return-from %cmd-append-next-line t))
    (%add-next-line vm)
    nil))

(defun %copy-pat-to-hold (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (let ((n (- pat-end pat-start)))
      (declare (type fixnum n))
      (%ensure-hold vm n)
      (when (plusp n)
        (if pat-virtual-p
            (sb-kernel:copy-ub8-from-system-area sap pat-vstart hold-buf 0 n)
            (replace hold-buf pat-buf :start2 pat-start :end2 pat-end)))
      (setf hold-len n))))

(defun %append-pat-to-hold (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (let* ((n (- pat-end pat-start))
           (new-len (+ hold-len 1 n)))
      (declare (type fixnum n new-len))
      (%ensure-hold vm new-len)
      (setf (aref hold-buf hold-len) delim)
      (when (plusp n)
        (if pat-virtual-p
            (sb-kernel:copy-ub8-from-system-area
             sap pat-vstart hold-buf (1+ hold-len) n)
            (replace hold-buf pat-buf
                     :start1 (1+ hold-len)
                     :start2 pat-start :end2 pat-end)))
      (setf hold-len new-len))))

(defun %copy-hold-to-pat (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (%set-pat-from vm hold-buf hold-len)))

(defun %append-hold-to-pat (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (%ensure-pat-append vm (1+ hold-len))
    (setf (aref pat-buf pat-end) delim)
    (when (plusp hold-len)
      (replace pat-buf hold-buf
               :start1 (1+ pat-end) :end2 hold-len))
    (incf pat-end (1+ hold-len))
    (setf first-delim -2
          has-more-delims t)))

(defun %exchange-pat-and-hold (vm)
  "Swap the pattern space and the hold space.  Swap the buffers, and copy
nothing."
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (%normalize-pat vm)
    (rotatef pat-buf hold-buf)
    (rotatef pat-end hold-len)
    (setf first-delim -2
          has-more-delims t)))

(defun %cmd-s (vm cmd)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    ;; A pattern space that is still in the input is matched there.
    (unless pat-virtual-p
      (%normalize-pat vm))
    (let ((spec (sed-cmd-arg cmd))
          (ssl (or subst-slab
                   (setf subst-slab
                         (make-out-slab
                          :buf (make-array 65536 :element-type '(unsigned-byte 8)))))))
      (when dbg
        (setf (aref dbg-regs 0) -1))
      (multiple-value-bind (nb nlen matched)
          (if pat-virtual-p
              (%apply-subst spec (sb-sys:sap+ sap pat-vstart) pat-end
                            regs utf8 ssl (when dbg dbg-regs))
              (sb-sys:with-pinned-objects (pat-buf)
                (%apply-subst spec (sb-sys:vector-sap pat-buf) pat-end
                              regs utf8 ssl (when dbg dbg-regs))))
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
          ;; NB is the buffer of SSL: it becomes the pattern space,
          ;; and the old pattern buffer becomes the slab's.
          (setf (slab-buf ssl) pat-buf
                pat-buf nb
                pat-start 0
                pat-end nlen
                pat-virtual-p nil
                first-delim -2
                has-more-delims t)
          (when (sspec-exec-p spec)
            (%exec-pattern-space vm))
          (when (sspec-print-p spec)
            (%emit-pat-slice out-slab pat-buf 0 pat-end
                             pat-has-delim delim))
          (when (sspec-write-file spec)
            (%write-slice-to-file vm (sspec-write-file spec)
                                  0 pat-end pat-has-delim)))))))

(defun %cmd-y (vm cmd)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    (%normalize-pat vm)
    (multiple-value-bind (nb nlen)
        (%apply-y-to-buf (sed-cmd-arg cmd) pat-buf pat-end utf8)
      (if (eq nb pat-buf)
          (setf pat-end nlen
                first-delim -2
                has-more-delims t)
          (%set-pat-from vm nb nlen)))))

(defun %run-command (vm cmd pc)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    ;; Run CMD, which is at PC.  Return the next PC, or -1
    ;; when the cycle ends.
    (declare (type sed-cmd cmd) (type fixnum pc))
    (ecase (sed-cmd-op cmd)
      ((#\{ #\}) (incf pc))
      (#\d (setf suppress-autoprint t)
       (return-from %run-command -1))
      (#\D (if (%cmd-delete-first-line vm)
               (return-from %run-command -1)
               (setf pc 0)))
      (#\p
       (%emit-pat-range vm pat-start pat-end pat-has-delim)
       (incf pc))
      (#\P
       (let ((nl (%find-first-delim vm)))
         (declare (type fixnum nl))
         (%emit-pat-range vm pat-start
                          (if (< nl 0) pat-end nl)
                          (if (< nl 0) pat-has-delim t)))
       (incf pc))
      (#\l
       (%normalize-pat vm)
       (%emit-l-escaped out-slab pat-buf pat-end
                        (sed-cmd-exit-code cmd) delim)
       (incf pc))
      (#\=
       (%emit-line-number out-slab line-no delim)
       (incf pc))
      (#\q
       (setf exit-code (sed-cmd-exit-code cmd) quit-p t
             dbg-quit t)
       (return-from %run-command -1))
      (#\Q
       (setf exit-code (sed-cmd-exit-code cmd)
             quit-p t
             dbg-quit t
             suppress-autoprint t)
       (return-from %run-command -1))
      (#\n (when (%cmd-next-line vm pc)
             (return-from %run-command -1))
       (incf pc))
      (#\N (when (%cmd-append-next-line vm pc)
             (return-from %run-command -1))
       (incf pc))
      (#\h (%copy-pat-to-hold vm) (incf pc))
      (#\H (%append-pat-to-hold vm) (incf pc))
      (#\g (%copy-hold-to-pat vm) (incf pc))
      (#\G (%append-hold-to-pat vm) (incf pc))
      (#\x (%exchange-pat-and-hold vm) (incf pc))
      (#\z
       (setf pat-start 0
             pat-end 0
             pat-virtual-p nil
             first-delim -1
             has-more-delims nil)
       (incf pc))
      (#\s (%cmd-s vm cmd) (incf pc))
      (#\y (%cmd-y vm cmd) (incf pc))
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
       (return-from %run-command -1))
      (#\r
       (let ((bytes (%read-file-bytes-silent (sed-cmd-arg cmd))))
         (when (and bytes (plusp (length bytes)))
           (push (cons :raw bytes) append-queue)))
       (incf pc))
      (#\R
       (let ((line (%read-next-line-from-stream
                    (%get-read-stream vm (sed-cmd-arg cmd))
                    delim)))
         (when line
           (push (cons :raw line) append-queue)))
       (incf pc))
      (#\w
       (%write-slice-to-file vm (sed-cmd-arg cmd)
                             pat-start pat-end pat-has-delim)
       (incf pc))
      (#\W
       (let ((nl (%find-first-delim vm)))
         (declare (type fixnum nl))
         (%write-slice-to-file vm (sed-cmd-arg cmd)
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
             (%exec-pattern-space vm)))
       (incf pc))
      (#\F
       (let ((fbytes (string-bytes filename)))
         (slab-append-u8 out-slab fbytes)
         (slab-append-byte out-slab delim))
       (incf pc)))
    (when dbg
      (debug-after out-slab (sed-cmd-op cmd)
                   pat-buf pat-start pat-end
                   hold-buf hold-len))
    pc))

(defun %run-cycle (vm)
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-vm (vm)
    ;; Run the commands on the pattern space that was read, or
    ;; on the one a cycle left unfinished.
    (let ((pc (or pending-pc 0))
          (resuming (and pending-pc t)))
      (declare (type fixnum pc))
      (setf subst-since-branch pending-flag
            suppress-autoprint nil
            dbg-quit nil
            pending-pc nil
            pending-flag nil)
      (when (and dbg (not resuming))
        (debug-input out-slab filename line-no)
        (debug-buffer out-slab "PATTERN: " pat-buf pat-start pat-end))
      (loop while (and (< pc ncmds) (not write-err))
            for cmd of-type sed-cmd = (svref cmds pc)
            do (when (and dbg (not resuming))
                 (debug-visit out-slab dbg pc cmd))
               (if (and (not resuming)
                        (not (%cmd-active-fast-p vm cmd pc)))
                   (setf pc (if (char= (sed-cmd-op cmd) #\{)
                                (the fixnum (sed-cmd-arg cmd))
                                (1+ pc)))
                   (let ((next-pc (%run-command vm cmd pc)))
                     (declare (type fixnum next-pc))
                     (when (< next-pc 0)
                       (return))
                     (setf pc next-pc)))
               (setf resuming nil)
               (%maybe-flush-slab vm))
      (when dbg
        (when (>= pc ncmds)
          (debug-arrive out-slab dbg ncmds))
        (unless dbg-quit
          (debug-emit out-slab (format nil "END-OF-CYCLE:~%"))))
      (unless (or quiet suppress-autoprint write-err)
        (%emit-pat-range vm pat-start pat-end pat-has-delim))
      (%flush-append-queue vm)
      (%maybe-flush-slab vm))))

(defun %start-run (vm program sap len out-slab last-file-p out-fd
                   release-mmap-p filename persistent-p)
  "Set up VM for a call of `interpret-program'."
  (declare (type sed-vm-state vm)
           (type sed-program program)
           (type fixnum len))
  (let* ((cmds (sed-program-commands program))
         (ncmds (length cmds))
         (reg-len (* 2 (1+ +re-max-regnum+)))
         (dbg-p (sed-program-debug program)))
    (setf (vm-cmds vm) cmds
          (vm-ncmds vm) ncmds
          (vm-delim vm) (sed-program-line-delim program)
          (vm-quiet vm) (sed-program-quiet-p program)
          (vm-utf8 vm) (sed-program-utf8 program)
          (vm-posix vm) (sed-program-posix program)
          (vm-regs vm) (if (= (length (vm-regs vm)) reg-len)
                           (vm-regs vm)
                           (make-array reg-len :element-type 'fixnum
                                               :initial-element -1))
          (vm-sap vm) sap
          (vm-len vm) len
          (vm-out-slab vm) out-slab
          (vm-out-fd vm) out-fd
          (vm-release-mmap-p vm) release-mmap-p
          (vm-last-file-p vm) last-file-p
          (vm-persistent-p vm) persistent-p
          (vm-filename vm) filename
          (vm-dbg vm) (when dbg-p
                        (make-debug-state-for program))
          (vm-dbg-regs vm) (if (and dbg-p (/= (length (vm-dbg-regs vm)) reg-len))
                               (make-array reg-len :element-type 'fixnum
                                                   :initial-element -1)
                               (vm-dbg-regs vm))
          (vm-pat-start vm) 0
          (vm-pat-end vm) 0
          (vm-pat-has-delim vm) t
          (vm-first-delim vm) -1
          (vm-has-more-delims vm) nil
          (vm-pat-virtual-p vm) nil
          (vm-pos vm) 0
          (vm-append-queue vm) nil
          (vm-write-err vm) nil
          (vm-pending-pc vm) nil
          (vm-pending-flag vm) nil
          (vm-released-to vm) 0)
    ;; Ranges that start at line 0 are active from the start.
    (unless (and (vm-in-range vm)
                 (= (length (the simple-vector (vm-in-range vm))) ncmds))
      (let ((v (make-array ncmds :initial-element nil)))
        (dotimes (i ncmds)
          (let ((a1 (sed-cmd-addr1 (svref cmds i))))
            (when (and a1 (eq (sed-addr-kind a1) :line)
                       (zerop (sed-addr-n1 a1)))
              (setf (svref v i) t))))
        (setf (vm-in-range vm) v)))
    (unless (and (vm-range-end-line vm)
                 (= (length (the fixnum-vector (vm-range-end-line vm))) ncmds))
      (setf (vm-range-end-line vm)
            (make-array ncmds :element-type 'fixnum :initial-element -1)))
    (unless (vm-write-files vm)
      (setf (vm-write-files vm) (make-hash-table :test 'equal)))
    (unless (vm-read-files vm)
      (setf (vm-read-files vm) (make-hash-table :test 'equal)))))

(defun %finish-run (vm)
  "Flush the files the commands wrote.  Close them, if the input is not
continued in a later call."
  (declare (type sed-vm-state vm)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((vm-persistent-p vm)
     (maphash (lambda (k s) (declare (ignore k)) (ignore-errors (force-output s)))
              (vm-write-files vm))
     (when (vm-last-file-p vm)
       (close-vm-state-files vm)))
    (t
     (maphash (lambda (k s)
                (declare (ignore k))
                (ignore-errors (force-output s) (close s)))
              (vm-write-files vm))
     (maphash (lambda (k s) (declare (ignore k)) (when s (ignore-errors (close s))))
              (vm-read-files vm)))))

(defun interpret-program (program sap len out-slab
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
  (let ((vm (or state (make-sed-vm-state :line-no (1- start-line)))))
    (%start-run vm program sap len out-slab last-file-p out-fd release-mmap-p
                filename (and state t))
    (unwind-protect
         (with-vm (vm)
           (when (and persistent-p (vm-resume-pc vm))
             (%resume-saved-cycle vm))
           (loop while (and (not quit-p) (or pending-pc (%read-next-line vm)))
                 do (%run-cycle vm)))
      (%finish-run vm))
    (values (if (vm-write-err vm) +exit-fatal+ (vm-exit-code vm))
            (1+ (vm-line-no vm))
            (vm-quit-p vm)
            (vm-write-err vm))))

;;; interpreter.cl ends here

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
;; `run-program-on-sap' reads a line into the pattern space, runs the commands
;; on it and writes the output to a slab.  Scripts that `script.cl' finds a
;; fast path for do not come here.

;;; Code:

(in-package :sed.api)

(declaim (optimize (speed 3) (safety 1)))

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
         (suppress-autoprint nil)
         (subst-since-branch nil)
         (dbg-quit nil)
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
                  (set-pat-from (src n)
                    ;; Make the first N bytes of SRC the pattern space.
                    (declare (type ub8-vector src) (type fixnum n))
                    (ensure-pat-fresh n)
                    (when (plusp n)
                      (replace pat-buf src :end2 n))
                    (setf pat-end n
                          first-delim -2
                          has-more-delims t))
                  (exec-pattern-space ()
                    (let* ((cmd-bytes (subseq pat-buf pat-start pat-end))
                           (out (%run-shell-command cmd-bytes))
                           (olen (length out)))
                      ;; GNU sed strips one trailing newline (or delim) from command stdout.
                      (when (and (plusp olen) (= (aref out (1- olen)) delim))
                        (decf olen))
                      (set-pat-from out olen)))
                  (resume-saved-cycle ()
                    ;; Finish the cycle that n or N left at the end of the
                    ;; last file.
                    (let* ((saved (vm-resume-pat state))
                           (n (length saved)))
                      (set-pat-from saved n)
                      (setf pat-has-delim t
                            resume-pc (vm-resume-pc state)
                            resume-flag (vm-resume-flag state)
                            append-queue (vm-resume-queue state)
                            (vm-resume-pc state) nil
                            (vm-resume-pat state) nil
                            (vm-resume-queue state) nil)))
                  ;; The commands that take more than a few lines.  Those
                  ;; that can end the cycle return true when they did.
                  (cmd-delete-first-line ()
                    (let ((nl (find-first-delim)))
                      (declare (type fixnum nl))
                      (cond
                        ((< nl 0)
                         (setf suppress-autoprint t
                               dbg-quit t)
                         t)
                        (t
                         (setf pat-start (1+ nl)
                               first-delim (if has-more-delims -2 -1))
                         nil))))
                  (cmd-next-line (pc)
                    (declare (type fixnum pc))
                    (when (and (>= pos len) (defer-cycle pc subst-since-branch))
                      (setf suppress-autoprint t
                            dbg-quit t)
                      (return-from cmd-next-line t))
                    (unless quiet
                      (%emit-pat-slice out-slab pat-buf pat-start pat-end
                                       pat-has-delim delim))
                    (flush-append-queue)
                    (unless (read-next-line)
                      (setf suppress-autoprint t)
                      (return-from cmd-next-line t))
                    (setf subst-since-branch nil)
                    nil)
                  (add-next-line ()
                    ;; N: add the delimiter and the next line to the pattern space.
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
                              pos (if (< nl 0) len (1+ nl))))))
                  (cmd-append-next-line (pc)
                    (declare (type fixnum pc))
                    (when (and (>= pos len) (defer-cycle pc subst-since-branch))
                      (setf suppress-autoprint t
                            dbg-quit t)
                      (return-from cmd-append-next-line t))
                    (when (>= pos len)
                      ;; No next line: GNU sed prints the pattern space and
                      ;; exits, unless POSIXLY_CORRECT asks it not to.
                      (when dbg
                        (debug-emit out-slab (format nil "END-OF-CYCLE:~%"))
                        (setf dbg-quit t))
                      (unless (or quiet posix)
                        (%emit-pat-slice out-slab pat-buf pat-start pat-end
                                         pat-has-delim delim))
                      (setf suppress-autoprint t)
                      (return-from cmd-append-next-line t))
                    (add-next-line)
                    nil)
                  (copy-pat-to-hold ()
                    (let ((n (- pat-end pat-start)))
                      (declare (type fixnum n))
                      (ensure-hold n)
                      (when (plusp n)
                        (replace hold-buf pat-buf :start2 pat-start :end2 pat-end))
                      (setf hold-len n)))
                  (append-pat-to-hold ()
                    (let* ((n (- pat-end pat-start))
                           (new-len (+ hold-len 1 n)))
                      (declare (type fixnum n new-len))
                      (ensure-hold new-len)
                      (setf (aref hold-buf hold-len) delim)
                      (when (plusp n)
                        (replace hold-buf pat-buf
                                 :start1 (1+ hold-len)
                                 :start2 pat-start :end2 pat-end))
                      (setf hold-len new-len)))
                  (copy-hold-to-pat ()
                    (set-pat-from hold-buf hold-len))
                  (append-hold-to-pat ()
                    (ensure-pat-append (1+ hold-len))
                    (setf (aref pat-buf pat-end) delim)
                    (when (plusp hold-len)
                      (replace pat-buf hold-buf
                               :start1 (1+ pat-end) :end2 hold-len))
                    (incf pat-end (1+ hold-len))
                    (setf first-delim -2
                          has-more-delims t))
                  (exchange-pat-and-hold ()
                    (let* ((n (- pat-end pat-start))
                           (saved-pat (subseq pat-buf pat-start pat-end)))
                      (declare (type fixnum n))
                      (copy-hold-to-pat)
                      (ensure-hold n)
                      (when (plusp n)
                        (replace hold-buf saved-pat :end2 n))
                      (setf hold-len n)))
                  (cmd-s (cmd)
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
                          (set-pat-from nb nlen)
                          (when (sspec-exec-p spec)
                            (exec-pattern-space))
                          (when (sspec-print-p spec)
                            (%emit-pat-slice out-slab pat-buf 0 pat-end
                                             pat-has-delim delim))
                          (when (sspec-write-file spec)
                            (write-slice-to-file (sspec-write-file spec)
                                                 0 pat-end pat-has-delim))))))
                  (cmd-y (cmd)
                    (normalize-pat)
                    (multiple-value-bind (nb nlen)
                        (%apply-y-to-buf (sed-cmd-arg cmd) pat-buf pat-end utf8)
                      (if (eq nb pat-buf)
                          (setf pat-end nlen
                                first-delim -2
                                has-more-delims t)
                          (set-pat-from nb nlen))))
                  (run-command (cmd pc)
                    ;; Run CMD, which is at PC.  Return the next PC, or -1
                    ;; when the cycle ends.
                    (declare (type sed-cmd cmd) (type fixnum pc))
                    (ecase (sed-cmd-op cmd)
                      ((#\{ #\}) (incf pc))
                      (#\d (setf suppress-autoprint t)
                       (return-from run-command -1))
                      (#\D (if (cmd-delete-first-line)
                               (return-from run-command -1)
                               (setf pc 0)))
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
                       (return-from run-command -1))
                      (#\Q
                       (setf exit-code (sed-cmd-exit-code cmd)
                             quit-p t
                             dbg-quit t
                             suppress-autoprint t)
                       (return-from run-command -1))
                      (#\n (when (cmd-next-line pc)
                             (return-from run-command -1))
                       (incf pc))
                      (#\N (when (cmd-append-next-line pc)
                             (return-from run-command -1))
                       (incf pc))
                      (#\h (copy-pat-to-hold) (incf pc))
                      (#\H (append-pat-to-hold) (incf pc))
                      (#\g (copy-hold-to-pat) (incf pc))
                      (#\G (append-hold-to-pat) (incf pc))
                      (#\x (exchange-pat-and-hold) (incf pc))
                      (#\z
                       (setf pat-start 0
                             pat-end 0
                             first-delim -1
                             has-more-delims nil)
                       (incf pc))
                      (#\s (cmd-s cmd) (incf pc))
                      (#\y (cmd-y cmd) (incf pc))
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
                       (return-from run-command -1))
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
                                   hold-buf hold-len))
                    pc)
                  (run-cycle ()
                    ;; Run the commands on the pattern space that was read, or
                    ;; on the one a cycle left unfinished.
                    (let ((pc (or resume-pc 0))
                          (resuming (and resume-pc t)))
                      (declare (type fixnum pc))
                      (setf subst-since-branch resume-flag
                            suppress-autoprint nil
                            dbg-quit nil
                            resume-pc nil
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
                                   (let ((next-pc (run-command cmd pc)))
                                     (declare (type fixnum next-pc))
                                     (when (< next-pc 0)
                                       (return))
                                     (setf pc next-pc)))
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
           (declare (inline cmd-active-fast-p find-first-delim maybe-flush-slab))
           (when (and state (vm-resume-pc state))
             (resume-saved-cycle))
           (loop while (and (not quit-p) (or resume-pc (read-next-line)))
                 do (run-cycle)))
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

;;; interpreter.cl ends here

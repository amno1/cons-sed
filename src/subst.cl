;;; subst.cl --- zero-copy output slabs, 16-way specialized s///, and parallel mmap execution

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

;; High-speed substitution engine for sed:
;;   - `out-slab': reusable contiguous byte buffer per worker thread.
;;   - `sed-subst-chunk': compile-time 16-way specialization over
;;     (global-p, quiet-p, regex-p, dynamic-rep-p), bypassing `vm-body' on
;;     pure literals and deferring line framing in -n /p mode.
;;   - `sed-subst-check-chunk': zero-allocation match existence pre-pass for -i.
;;   - `sed-patch-in-place-chunk': zero-copy equal-length literal patch for -i.
;;   - `sed-subst-sap-parallel': parallel chunking on line boundaries via
;;     `conslib.pool:run-parallel' and ordered output via `conslib.io:full-write'.

;;; Code:

(in-package :sed.api)

(declaim (optimize (speed 3) (safety 1)))

;;; Per-thread reusable output slab

(sb-ext:defglobal +empty-ub8+
  (make-array 0 :element-type '(unsigned-byte 8)))

(defconstant +wave-chunk-bytes+ (* 1024 1024)
  "1 MiB target chunk size: keeps double-buffered wave slabs L3-resident.")

(defconstant +wave-slab-init-bytes+ (* 1280 1024)
  "1.25 MiB initial slab: absorbs 1 MiB line-snap overhang + ~20% growth.")

(defstruct (out-slab (:conc-name slab-) (:copier nil))
  (buf +empty-ub8+ :type ub8-vector)
  (len 0 :type fixnum)
  (init-cap (* 4 1024 1024) :type fixnum)
  (allow-pass nil :type boolean)
  (pass-sap nil :type (or null sb-sys:system-area-pointer))
  (pass-len 0 :type fixnum)
  (aux nil :type (or null out-slab)))

(declaim (inline slab-reset slab-set-passthrough slab-ensure
                 slab-append-sap slab-append-u8 slab-append-u8-slice slab-append-byte))
(defun slab-reset (slab)
  (declare (type out-slab slab))
  (loop for s of-type (or null out-slab) = slab then (slab-aux s)
        while s
        do (setf (slab-len s) 0
                 (slab-pass-sap s) nil
                 (slab-pass-len s) 0))
  slab)

(defun slab-ensure (slab extra)
  (declare (type out-slab slab) (type fixnum extra) (optimize (speed 3) (safety 0)))
  (let* ((buf (slab-buf slab))
         (cap (length buf))
         (need (+ (slab-len slab) extra)))
    (declare (type fixnum cap need))
    (when (> need cap)
      (let* ((new-cap (if (zerop cap)
                          (max need (slab-init-cap slab))
                          (max need (ash cap 1))))
             (new-buf (make-array new-cap :element-type '(unsigned-byte 8))))
        (when (plusp (slab-len slab))
          (replace new-buf buf :end2 (slab-len slab)))
        (setf (slab-buf slab) new-buf)))))

(defun slab-append-sap (slab sap start end)
  (declare (type out-slab slab)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (optimize (speed 3) (safety 0)))
  (let ((n (- end start)))
    (declare (type fixnum n))
    (when (plusp n)
      (slab-ensure slab n)
      (let ((dst (slab-buf slab))
            (at (slab-len slab)))
        (declare (type ub8-vector dst) (type fixnum at))
        (cond
          ;; Most pieces are short, and the library call costs more than
          ;; the copy.
          ((< n 8)
           (dotimes (i n)
             (setf (aref dst (+ at i)) (sb-sys:sap-ref-8 sap (+ start i)))))
          ((<= n 16)
           (sb-sys:with-pinned-objects (dst)
             (let ((to (sb-sys:vector-sap dst)))
               (setf (sb-sys:sap-ref-64 to at)
                     (sb-sys:sap-ref-64 sap start)
                     (sb-sys:sap-ref-64 to (+ at (- n 8)))
                     (sb-sys:sap-ref-64 sap (+ start (- n 8)))))))
          (t
           (sb-kernel:copy-ub8-from-system-area sap start dst at n))))
      (incf (slab-len slab) n))))

(defun slab-set-passthrough (slab sap start end)
  "Record SAP[START..END) for zero-copy write when SLAB permits passthrough
and has no buffered bytes; otherwise append into SLAB-BUF."
  (declare (type out-slab slab)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (optimize (speed 3) (safety 0))
           ;; A SAP stored in a struct slot is boxed.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (- end start)))
    (declare (type fixnum n))
    (when (plusp n)
      (if (and (slab-allow-pass slab) (zerop (slab-len slab)))
          (setf (slab-pass-sap slab) (sb-sys:sap+ sap start)
                (slab-pass-len slab) n)
          (slab-append-sap slab sap start end)))))

(defun slab-append-u8 (slab vec)
  (declare (type out-slab slab) (type ub8-vector vec) (optimize (speed 3) (safety 0)))
  (let ((n (length vec)))
    (declare (type fixnum n))
    (when (plusp n)
      (slab-ensure slab n)
      (if (< n 8)
          (let ((dst (slab-buf slab))
                (at (slab-len slab)))
            (declare (type ub8-vector dst) (type fixnum at))
            (dotimes (i n)
              (setf (aref dst (+ at i)) (aref vec i))))
          (replace (slab-buf slab) vec :start1 (slab-len slab) :end2 n))
      (incf (slab-len slab) n))))

(defun slab-append-u8-slice (slab vec start end)
  (declare (type out-slab slab) (type ub8-vector vec)
           (type fixnum start end) (optimize (speed 3) (safety 0)))
  (let ((n (- end start)))
    (declare (type fixnum n))
    (when (plusp n)
      (slab-ensure slab n)
      (replace (slab-buf slab) vec :start1 (slab-len slab) :start2 start :end2 end)
      (incf (slab-len slab) n))))

(defun slab-append-byte (slab byte)
  (declare (type out-slab slab)
           (type (unsigned-byte 8) byte)
           (optimize (speed 3) (safety 0)))
  (slab-ensure slab 1)
  (setf (aref (slab-buf slab) (slab-len slab)) byte)
  (incf (slab-len slab)))

;;; Substitution specification & replacement parsing

(defstruct (subst-spec (:conc-name sspec-) (:copier nil))
  (regexp nil)                          ; compiled-regexp
  (literal (make-array 0 :element-type '(unsigned-byte 8)) :type ub8-vector)
  (rare-a 0 :type fixnum)
  (rare-b 0 :type fixnum)
  (case-fold nil :type boolean)
  (rep-bytes (make-array 0 :element-type '(unsigned-byte 8)) :type ub8-vector)
  ;; Simple-vector of fixnums (register index 0..9) and UB8-VECTORs (literal pieces)
  (rep-ops #() :type simple-vector)
  (global-p nil :type boolean)
  (quiet-p nil :type boolean)
  (print-p nil :type boolean)
  (regex-p t :type boolean)
  (dynamic-rep-p nil :type boolean)
  (nth 1 :type fixnum)                  ; occurrence N (when not global-p)
  (line-delim 10 :type (unsigned-byte 8))
  (charset-run nil :type (or null charset-run))
  (eol-suffix nil :type (or null eol-suffix))
  (whole-line-case nil :type (member nil :upper :lower))
  (write-file nil :type (or null string))
  (exec-p nil :type boolean))

(declaim (inline %apply-case-code emit-replacement))
(defun %apply-case-code (code mode utf8)
  (declare (type fixnum code) (type keyword mode))
  (cond
    ((eq mode :none) code)
    ((< code 128)
     (cond
       ((and (eq mode :upper) (<= 97 code 122)) (- code 32))
       ((and (eq mode :lower) (<= 65 code 90))  (+ code 32))
       (t code)))
    (utf8
     (let ((ch (code-char code)))
       (char-code (if (eq mode :upper) (char-upcase ch) (char-downcase ch)))))
    (t code)))

(declaim (inline %slab-append-utf8-code))
(defun %slab-append-utf8-code (slab code)
  "Encode Unicode CODE as UTF-8 directly into SLAB without consing."
  (declare (type out-slab slab)
           (type fixnum code)
           (optimize (speed 3) (safety 0)))
  (cond
    ((< code #x80)
     (slab-append-byte slab (the (unsigned-byte 8) code)))
    ((< code #x800)
     (slab-ensure slab 2)
     (let ((buf (slab-buf slab))
           (len (slab-len slab)))
       (declare (type ub8-vector buf) (type fixnum len))
       (setf (aref buf len)       (logior #xc0 (ash code -6))
             (aref buf (1+ len))  (logior #x80 (logand code #x3f))
             (slab-len slab)      (+ len 2))))
    ((< code #x10000)
     (slab-ensure slab 3)
     (let ((buf (slab-buf slab))
           (len (slab-len slab)))
       (declare (type ub8-vector buf) (type fixnum len))
       (setf (aref buf len)       (logior #xe0 (ash code -12))
             (aref buf (1+ len))  (logior #x80 (logand (ash code -6) #x3f))
             (aref buf (+ len 2)) (logior #x80 (logand code #x3f))
             (slab-len slab)      (+ len 3))))
    (t
     (slab-ensure slab 4)
     (let ((buf (slab-buf slab))
           (len (slab-len slab)))
       (declare (type ub8-vector buf) (type fixnum len))
       (setf (aref buf len)       (logior #xf0 (ash code -18))
             (aref buf (1+ len))  (logior #x80 (logand (ash code -12) #x3f))
             (aref buf (+ len 2)) (logior #x80 (logand (ash code -6) #x3f))
             (aref buf (+ len 3)) (logior #x80 (logand code #x3f))
             (slab-len slab)      (+ len 4))))))

(defmacro %define-find-nonascii-tiers ()
  `(progn
     ,@(loop for tier in (compiled-tiers)
             for width = (the fixnum (tier-width tier))
             for shift = (the (integer 0 3) (tier-lane-shift tier))
             for wbits = (if (eq tier :scalar) 8 64)
             for fn = (%tier-fn-name '%find-nonascii-sap tier)
             collect
             `(defun ,fn (sap start end)
                (declare (type sb-sys:system-area-pointer sap)
                         (type fixnum start end)
                         (optimize (speed 3) (safety 0)))
                (let ((i start))
                  (declare (type fixnum i))
                  ,@(when (plusp width)
                      `((loop while (<= (+ i ,width) end)
                              do (let ((m (the (unsigned-byte ,wbits)
                                               (%nonascii-mask-8/tier
                                                ,tier (%load-8/tier ,tier sap i)))))
                                   (declare (type (unsigned-byte ,wbits) m))
                                   (when (plusp m)
                                     (return-from ,fn
                                       (+ i (ash (the (mod 64) (ftzcnt m)) ,(- shift))))))
                                 (incf i ,width))))
                  (loop while (< i end)
                        when (>= (sb-sys:sap-ref-8 sap i) 128)
                          do (return-from ,fn i)
                        do (incf i))
                  end)))
     (defun %find-nonascii-sap (sap start end)
       "Return the index of the first byte >= 128 in SAP[START..END), or END."
       (declare (type sb-sys:system-area-pointer sap)
                (type fixnum start end)
                (optimize (speed 3) (safety 0))
                (sb-ext:muffle-conditions sb-ext:compiler-note))
       (ecase (simd-tier)
         ,@(loop for tier in (compiled-tiers)
                 collect `(,tier (,(%tier-fn-name '%find-nonascii-sap tier) sap start end)))))))

(%define-find-nonascii-tiers)

(defun %append-cased-sap (slab sap start end case-mode next-case utf8)
  "Append SAP[START..END) to SLAB applying CASE-MODE and NEXT-CASE.
Returns updated NEXT-CASE."
  (declare (type out-slab slab)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type keyword case-mode next-case)
           (optimize (speed 3) (safety 0)))
  (let ((pos start))
    (declare (type fixnum pos))
    (flet ((append-one (eff)
             (declare (type keyword eff))
             (let ((b (sb-sys:sap-ref-8 sap pos)))
               (declare (type (unsigned-byte 8) b))
               (if (or (not utf8) (< b 128))
                   (progn
                     (slab-append-byte slab
                                       (the (unsigned-byte 8)
                                            (%apply-case-code b eff nil)))
                     (incf pos))
                   (multiple-value-bind (cp next-pos)
                       (utf8-decode-sap sap pos end)
                     (declare (type fixnum cp next-pos))
                     (let ((mapped (%apply-case-code cp eff t)))
                       (if (= mapped cp)
                           (slab-append-sap slab sap pos next-pos)
                           (%slab-append-utf8-code slab mapped)))
                     (setf pos next-pos))))))
      (declare (inline append-one))
      (when (and (< pos end) (not (eq next-case :none)))
        (append-one next-case)
        (setf next-case :none))
      (when (eq case-mode :none)
        (when (< pos end)
          (slab-append-sap slab sap pos end))
        (return-from %append-cased-sap next-case))
      (let ((tier (simd-tier)))
        (when (and (not utf8) (< pos end))
          (let ((rem (- end pos))
                (out-pos (slab-len slab)))
            (declare (type fixnum rem out-pos))
            (slab-ensure slab rem)
            (let ((buf (slab-buf slab)))
              (declare (type ub8-vector buf))
              (cond
                ((and (>= rem 64) (tier-shuffle-p tier))
                 (sb-sys:with-pinned-objects (buf)
                   (simd-translit-range-sap
                    sap (sb-sys:sap+ (sb-sys:vector-sap buf) out-pos)
                    pos end
                    (if (eq case-mode :upper) 97 65)
                    25
                    (if (eq case-mode :upper) 224 32)))
                 (setf (slab-len slab) (+ out-pos rem)))
                (t
                 #+#.(cl:if (cl:eq sb-c:*backend-byte-order* :little-endian) '(and) '(or))
                 (when (and (not (eq tier :scalar)) (<= (+ pos 8) end))
                   (let ((lo-splat (if (eq case-mode :upper)
                                       #x6161616161616161
                                       #x4141414141414141)))
                     (declare (type (unsigned-byte 64) lo-splat))
                     (sb-sys:with-pinned-objects (buf)
                       (let ((dst-sap (sb-sys:vector-sap buf)))
                         (loop while (<= (+ pos 8) end)
                               do (let* ((v (sb-sys:sap-ref-64 sap pos))
                                         (msb (%mask-range-8/tier
                                               :swar v lo-splat
                                               #x1919191919191919 0)))
                                    (declare (type (unsigned-byte 64) v msb))
                                    (setf (sb-sys:sap-ref-64 dst-sap out-pos)
                                          (logxor v (ash msb -2))))
                                  (incf pos 8)
                                  (incf out-pos 8))))))
                 (let ((lo (if (eq case-mode :upper) 97 65))
                       (hi (if (eq case-mode :upper) 122 90)))
                   (declare (type (unsigned-byte 8) lo hi))
                   (loop while (< pos end)
                         for b of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 sap pos)
                         do (setf (aref buf out-pos)
                                  (if (<= lo b hi) (logxor b 32) b))
                            (incf pos)
                            (incf out-pos)))
                 (setf (slab-len slab) out-pos))))
            (return-from %append-cased-sap next-case)))
        (when (and utf8 (< pos end))
          (let ((lo (if (eq case-mode :upper) 97 65))
                (hi (if (eq case-mode :upper) 122 90))
                (lo-splat (if (eq case-mode :upper)
                              #x6161616161616161
                              #x4141414141414141))
                (use-swar-p (not (eq tier :scalar))))
            (declare (type (unsigned-byte 8) lo hi)
                     (type (unsigned-byte 64) lo-splat))
            ;; Ensure once for 1:1 length; only re-ensure if a rare Unicode
            ;; case mapping expands byte width (e.g., 2B -> 3B).
            (slab-ensure slab (- end pos))
            (when (and (tier-shuffle-p tier) (>= (- end pos) 64))
              (let ((delta (if (eq case-mode :upper) 224 32)))
                (declare (type (unsigned-byte 8) delta))
                (loop while (>= (- end pos) 64)
                      do (let* ((ascii-end (%find-nonascii-sap sap pos end))
                                (span (- ascii-end pos)))
                           (declare (type fixnum ascii-end span))
                           (when (< span 64)
                             (return))
                           (let ((old-len (slab-len slab)))
                             (declare (type fixnum old-len))
                             (slab-ensure slab span)
                             (let ((buf (slab-buf slab)))
                               (declare (type ub8-vector buf))
                               (sb-sys:with-pinned-objects (buf)
                                 (simd-translit-range-sap
                                  sap (sb-sys:sap+ (sb-sys:vector-sap buf) old-len)
                                  pos ascii-end lo 25 delta)))
                             (setf (slab-len slab) (+ old-len span)
                                   pos ascii-end))
                           (when (< pos end)
                             (append-one case-mode))))))
            (loop while (< pos end)
                  do (let ((buf (slab-buf slab))
                           (out-pos (slab-len slab)))
                       (declare (type ub8-vector buf)
                                (type fixnum out-pos))
                       (let ((cap (length buf)))
                         (declare (type fixnum cap))
                         (when (< (- cap out-pos) 4)
                           (slab-ensure slab (max 4 (- end pos)))
                           (setf buf (slab-buf slab)
                                 cap (length buf)))
                         (sb-sys:with-pinned-objects (buf)
                           (let ((dst-sap (sb-sys:vector-sap buf))
                                 (safe-end (- cap 4)))
                             (declare (type fixnum safe-end))
                             (loop while (and (< pos end) (<= out-pos safe-end))
                                   do (tagbody
                                         #+#.(cl:if (cl:eq sb-c:*backend-byte-order* :little-endian) '(and) '(or))
                                         (when (and use-swar-p
                                                    (<= (+ pos 8) end)
                                                    (<= (+ out-pos 8) cap))
                                           (let ((v (sb-sys:sap-ref-64 sap pos)))
                                             (declare (type (unsigned-byte 64) v))
                                             (unless (logtest v #x8080808080808080)
                                               (let ((msb (%mask-range-8/tier
                                                           :swar v lo-splat
                                                           #x1919191919191919 0)))
                                                 (declare (type (unsigned-byte 64) msb))
                                                 (setf (sb-sys:sap-ref-64 dst-sap out-pos)
                                                       (logxor v (ash msb -2))))
                                               (incf pos 8)
                                               (incf out-pos 8)
                                               (go continue-utf8))))
                                         (let ((b (sb-sys:sap-ref-8 sap pos)))
                                           (declare (type (unsigned-byte 8) b))
                                           (cond
                                             ((< b 128)
                                              (setf (sb-sys:sap-ref-8 dst-sap out-pos)
                                                    (if (<= lo b hi) (logxor b 32) b))
                                              (incf pos)
                                              (incf out-pos))
                                             (t
                                              (multiple-value-bind (cp next-pos)
                                                  (utf8-decode-sap sap pos end)
                                                (declare (type fixnum cp next-pos))
                                                (let ((mapped (%apply-case-code cp case-mode t)))
                                                  (cond
                                                    ((< mapped #x80)
                                                     (setf (sb-sys:sap-ref-8 dst-sap out-pos)
                                                           (the (unsigned-byte 8) mapped))
                                                     (incf out-pos))
                                                    ((< mapped #x800)
                                                     (setf (sb-sys:sap-ref-8 dst-sap out-pos)
                                                           (logior #xc0 (ash mapped -6))
                                                           (sb-sys:sap-ref-8 dst-sap (1+ out-pos))
                                                           (logior #x80 (logand mapped #x3f)))
                                                     (incf out-pos 2))
                                                    ((< mapped #x10000)
                                                     (setf (sb-sys:sap-ref-8 dst-sap out-pos)
                                                           (logior #xe0 (ash mapped -12))
                                                           (sb-sys:sap-ref-8 dst-sap (1+ out-pos))
                                                           (logior #x80 (logand (ash mapped -6) #x3f))
                                                           (sb-sys:sap-ref-8 dst-sap (+ out-pos 2))
                                                           (logior #x80 (logand mapped #x3f)))
                                                     (incf out-pos 3))
                                                    (t
                                                     (setf (sb-sys:sap-ref-8 dst-sap out-pos)
                                                           (logior #xf0 (ash mapped -18))
                                                           (sb-sys:sap-ref-8 dst-sap (1+ out-pos))
                                                           (logior #x80 (logand (ash mapped -12) #x3f))
                                                           (sb-sys:sap-ref-8 dst-sap (+ out-pos 2))
                                                           (logior #x80 (logand (ash mapped -6) #x3f))
                                                           (sb-sys:sap-ref-8 dst-sap (+ out-pos 3))
                                                           (logior #x80 (logand mapped #x3f)))
                                                     (incf out-pos 4))))
                                                (setf pos next-pos)))))
                                       continue-utf8))))
                         (setf (slab-len slab) out-pos))))
            (return-from %append-cased-sap next-case)))
      (loop while (< pos end)
            do (append-one case-mode))
      next-case))))

(defun emit-replacement (slab in-sap rep-ops registers &optional (utf8 t))
  (declare (type out-slab slab)
           (type sb-sys:system-area-pointer in-sap)
           (type simple-vector rep-ops)
           (type fixnum-vector registers)
           (optimize (speed 3) (safety 0))
           ;; The SAP is boxed at the full call to %APPEND-CASED-SAP.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with case-mode of-type keyword = :none
        with next-case of-type keyword = :none
        for i of-type fixnum below (length rep-ops)
        for op = (svref rep-ops i)
        do (cond
             ((typep op 'fixnum)
              (let* ((reg (the (integer 0 255) op))
                     (s (aref registers (* 2 reg)))
                     (e (aref registers (1+ (* 2 reg)))))
                (declare (type fixnum s e))
                (when (and (>= s 0) (> e s))
                  (if (and (eq case-mode :none) (eq next-case :none))
                      (slab-append-sap slab in-sap s e)
                      (setf next-case (%append-cased-sap slab in-sap s e
                                                         case-mode next-case utf8))))))
             ((typep op 'ub8-vector)
              (let ((vec (the ub8-vector op)))
                (when (plusp (length vec))
                  (if (and (eq case-mode :none) (eq next-case :none))
                      (slab-append-u8 slab vec)
                      (sb-sys:with-pinned-objects (vec)
                        (setf next-case (%append-cased-sap slab (sb-sys:vector-sap vec)
                                                           0 (length vec)
                                                           case-mode next-case utf8)))))))
             (t
              (ecase op
                (:case-upper      (setf case-mode :upper next-case :none))
                (:case-lower      (setf case-mode :lower next-case :none))
                (:case-next-upper (setf next-case :upper))
                (:case-next-lower (setf next-case :lower))
                (:case-end        (setf case-mode :none  next-case :none)))))))

(defun %control-arg-escape (text pos len)
  "Decode the \\cX in TEXT of length LEN, where POS is the index of the c.
Return the byte and the index after the escape."
  (declare (type string text)
           (type fixnum pos)
           (type fixnum len))
  (flet ((control (ch)
           (logxor (char-code (char-upcase ch)) 64)))
    (cond
      ;; With nothing to take, GNU sed leaves a backslash.
      ((>= (1+ pos) len)
       (values (char-code #\\) (1+ pos)))
      ((char/= (char text (1+ pos)) #\\)
       (values (control (char text (1+ pos))) (+ pos 2)))
      ;; A control-backslash is written with two backslashes.
      ((and (< (+ pos 2) len) (char= (char text (+ pos 2)) #\\))
       (values (control #\\) (+ pos 3)))
      (t
       (error 'sed-script-error
              :message "recursive escaping after \\c not allowed")))))

(defun numeric-escape (text pos)
  "Decode the sed escape \\xHH, \\oNNN, \\dNNN or \\cX in TEXT, where POS is
the index of its letter.  Return the byte and the index after the escape, or
NIL when the letter at POS starts none of them."
  ;; Script text may be any string; this runs once per escape.
  (declare (type string text)
           (type fixnum pos)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((kind (char text pos))
        (len (length text)))
    (flet ((digits (radix max)
             (loop for i of-type fixnum from (1+ pos)
                   repeat max
                   while (and (< i len) (digit-char-p (char text i) radix))
                   finally (return
                             ;; Without digits it is just the letter.
                             (if (= i (1+ pos))
                                 (values (char-code kind) i)
                                 (values (logand (parse-integer
                                                  text :start (1+ pos)
                                                       :end i :radix radix)
                                                 255)
                                         i))))))
      (case kind
        (#\x (digits 16 2))
        (#\o (digits 8 3))
        (#\d (digits 10 3))
        (#\c (%control-arg-escape text pos len))))))

(defun char-escape (text pos)
  "Decode the control or numeric escape in TEXT, where POS is the index of its
letter.  Return the character code and the index after the escape, or NIL when
TEXT has no such escape at POS."
  (declare (type string text)
           (type fixnum pos))
  (let ((code (case (char text pos)
                (#\a 7)
                (#\f 12)
                (#\n 10)
                (#\r 13)
                (#\t 9)
                (#\v 11))))
    (if code
        (values code (1+ pos))
        (numeric-escape text pos))))

(defstruct (template-parse (:conc-name tp-) (:copier nil))
  "What has been read of a replacement template: the TEMPLATE and the options
UTF8 and POSIX it is read with, the index I of the next character, the
operations OPS so far in reverse, the bytes LIT of the literal being read in
reverse, and whether a register or a case escape has been read."
  (template "" :type simple-string)
  (utf8 t)
  (posix nil)
  (i 0 :type fixnum)
  (ops nil :type list)
  (lit nil :type list)
  (dynamic-p nil)
  (has-case-ops nil))

(defun %tp-char (tp code)
  "Add the character CODE to the literal of TP, and go past the character that
was read."
  (declare (type template-parse tp))
  (dolist (b (code-to-utf8-bytes code (tp-utf8 tp)))
    (push b (tp-lit tp)))
  (incf (tp-i tp)))

(defun %tp-flush (tp)
  "End the literal of TP, and add it to its operations."
  (declare (type template-parse tp))
  (when (tp-lit tp)
    (let ((bytes (nreverse (tp-lit tp))))
      (push (replace (make-array (length bytes)
                                 :element-type '(unsigned-byte 8))
                     bytes)
            (tp-ops tp))
      (setf (tp-lit tp) nil))))

(defun %tp-register (tp n)
  "Add the register N to the operations of TP, and go past the character that
was read."
  (declare (type template-parse tp))
  (%tp-flush tp)
  (push n (tp-ops tp))
  (setf (tp-dynamic-p tp) t)
  (incf (tp-i tp)))

(defun %tp-case-op (tp op)
  "Add the case operation OP to the operations of TP, and go past the character
that was read."
  (declare (type template-parse tp))
  (%tp-flush tp)
  (push op (tp-ops tp))
  (setf (tp-has-case-ops tp) t)
  (incf (tp-i tp)))

(defun %tp-char-escape (tp)
  "Add the byte of the control or numeric escape at the index of TP, if there
is one.  Return true if there was."
  (declare (type template-parse tp))
  (multiple-value-bind (byte end)
      (char-escape (tp-template tp) (tp-i tp))
    (when byte
      (push byte (tp-lit tp))
      (setf (tp-i tp) end))))

(defun %tp-escape (tp)
  "Read the character after a backslash of the template of TP."
  (declare (type template-parse tp))
  (let* ((template (tp-template tp))
         (next (char template (tp-i tp)))
         (gnu (not (tp-posix tp))))
    (cond
      ((char<= #\1 next #\9)
       (%tp-register tp (- (char-code next) 48)))
      ((and gnu (char= next #\0))
       (%tp-register tp 0))
      ((and gnu (member next '(#\U #\L #\u #\l #\E)))
       (%tp-case-op tp (ecase next
                         (#\U :case-upper)
                         (#\L :case-lower)
                         (#\u :case-next-upper)
                         (#\l :case-next-lower)
                         (#\E :case-end))))
      ;; the test reads the escape, if there is one
      ((%tp-char-escape tp))
      (t
       (%tp-char tp (char-code next))))))

(defun %tp-read (tp)
  "Read all of the template of TP into it."
  (declare (type template-parse tp))
  (let ((template (tp-template tp)))
    (loop while (< (tp-i tp) (length template))
          do (let ((ch (char template (tp-i tp))))
               (cond
                 ((char= ch #\&)
                  (%tp-register tp 0))
                 ((char/= ch #\\)
                  (%tp-char tp (char-code ch)))
                 (t
                  (incf (tp-i tp))
                  (if (< (tp-i tp) (length template))
                      (%tp-escape tp)
                      (%tp-char tp (char-code #\\))))))
          finally (%tp-flush tp))))

(defun %tp-fold-case (ops len utf8)
  "The bytes that the operations OPS, a simple vector with no registers, write
for a template of LEN characters, with the case escapes applied."
  (declare (type fixnum len)
           ;; a SAP is boxed to call EMIT-REPLACEMENT
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((slab (make-out-slab
               :buf (make-array (max 16 len) :element-type '(unsigned-byte 8))))
        (dummy-regs (make-array 2 :element-type 'fixnum :initial-element -1)))
    (emit-replacement slab (null-sap) ops dummy-regs utf8)
    (subseq (slab-buf slab) 0 (slab-len slab))))

(defun parse-replacement-template (template &key (utf8 t) posix)
  "Parse the replacement TEMPLATE of an s command into the bytes of a
replacement without registers, the operations of one with registers, and
whether it has registers.  It has `&', `\\0' to `\\9', the control and numeric
escapes, other escaped literals, and the case escapes `\\L', `\\U', `\\l',
`\\u' and `\\E'.  POSIX turns off `\\0' and the case escapes."
  (declare (type string template))
  ;; Accumulates byte pieces, register indices, and case tokens.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((tp (make-template-parse :template (coerce template 'simple-string)
                                 :utf8 utf8 :posix posix)))
    (%tp-read tp)
    (let ((rev-ops (nreverse (tp-ops tp))))
      (cond
        ((tp-dynamic-p tp)
         (values (make-array 0 :element-type '(unsigned-byte 8))
                 (coerce rev-ops 'simple-vector)
                 t))
        ((tp-has-case-ops tp)
         ;; Fold purely static case escapes at compile time -> stays on
         ;; literal fast path.
         (values (%tp-fold-case (coerce rev-ops 'simple-vector)
                                (length template) utf8)
                 #() nil))
        (t
         (values (if rev-ops
                     (the ub8-vector (first rev-ops))
                     (make-array 0 :element-type '(unsigned-byte 8)))
                 #() nil))))))

(defun pure-literal-p (regexp line-delim)
  "If REGEXP is solely (EXACTN, SUCCEED) with non-empty ASCII-safe bytes not
containing LINE-DELIM, return its UB8-VECTOR literal, else NIL."
  (let ((ops (re-ops regexp)))
    (when (and (= (length ops) 2)
               (= (re-word-op (aref ops 0)) +re-exactn+)
               (= (re-word-op (aref ops 1)) +re-succeed+))
      (let ((lit (the ub8-vector (svref (re-consts regexp) (re-word-operand (aref ops 0))))))
        (when (and (plusp (length lit))
                   (not (find line-delim lit))
                   (or (not (re-case-fold regexp))
                       (every (lambda (b) (< b 128)) lit)))
          lit)))))

(defun %whole-line-case-mode (regexp rep-ops dynamic-p quiet-p print-p utf8 nth
                              write-file exec-p)
  "Return :UPPER or :LOWER for `s/.*/\\U&/' or `s/.*/\\L&/' (and non-quiet
C-locale `.+'), which reduce to a single transliteration pass (with per-line
UTF-8 decoding only when a chunk contains bytes >= #x80)."
  (when (and dynamic-p
             (or (not quiet-p) print-p)
             (= nth 1)
             (null write-file)
             (not exec-p)
             (not (re-multiline regexp)))
    (let* ((ops (re-ops regexp))
           (nops (length ops))
           (any-all-p
             (or (and (= nops 2)
                      (= (re-word-op (aref ops 0)) +re-skip-anychar+)
                      (= (re-word-op (aref ops 1)) +re-succeed+))
                 (and (not utf8)
                      (not quiet-p)
                      (= nops 3)
                      (= (re-word-op (aref ops 0)) +re-anychar+)
                      (= (re-word-op (aref ops 1)) +re-skip-anychar+)
                      (= (re-word-op (aref ops 2)) +re-succeed+)))))
      (when (and any-all-p
                 (or (= (length rep-ops) 2)
                     (and (= (length rep-ops) 3)
                          (eq (svref rep-ops 2) :case-end)))
                 (eql (svref rep-ops 1) 0))
        (case (svref rep-ops 0)
          (:case-upper :upper)
          (:case-lower :lower))))))

(declaim (inline %find-literal-sap))
(defun %find-literal-sap (sap from limit literal pat-len rare-a rare-b case-fold)
  "Find LITERAL (length PAT-LEN) in SAP[FROM..LIMIT), or return < 0."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum from limit pat-len rare-a rare-b)
           (type ub8-vector literal)
           (optimize (speed 3) (safety 0)))
  (if (= pat-len 1)
      (let ((b0 (aref literal 0)))
        (declare (type (unsigned-byte 8) b0))
        (if (and case-fold (<= 97 b0 122))
            (simd-find-bytes2-u8-sap-forward sap from limit b0 (- b0 32))
            (simd-find-u8-sap-forward sap from limit b0)))
      (simd-find-literal-sap-forward sap from limit literal rare-a rare-b case-fold)))

(defparameter *cr-lut-u8-table-cache*
  (make-hash-table :test 'eq :weakness :key :synchronized t))

(declaim (ftype (function ((simple-array (unsigned-byte 8) (128)) boolean)
                          (simple-array (unsigned-byte 8) (256)))
                %cr-lut-u8-table))
(defun %cr-lut-u8-table (wide negate-p)
  "Collapse a 128-byte (64B lo + 64B hi) charset-run nibble LUT into a 256-byte
lookup table (#x80 on match, 0 on miss), cached by (WIDE . NEGATE-P)."
  (declare (type (simple-array (unsigned-byte 8) (128)) wide)
           (type boolean negate-p)
           (optimize (speed 3) (safety 0)))
  (let ((cached (gethash wide *cr-lut-u8-table-cache*)))
    (when cached
      (let ((hit (if negate-p (cdr cached) (car cached))))
        (when hit
          (return-from %cr-lut-u8-table hit)))))
  (let ((tbl (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (b 256)
      (let ((in-set (plusp (logand (aref wide (logand b #x0f))
                                   (aref wide (+ 64 (ash b -4)))))))
        (when (if negate-p (not in-set) in-set)
          (setf (aref tbl b) #x80))))
    (let ((cell (or (gethash wide *cr-lut-u8-table-cache*)
                    (setf (gethash wide *cr-lut-u8-table-cache*) (cons nil nil)))))
      (if negate-p
          (setf (cdr cell) tbl)
          (setf (car cell) tbl)))
    tbl))

(defparameter *utf8-ascii-u8-table-cache*
  (make-hash-table :test 'eq :weakness :key :synchronized t))

(declaim (ftype (function (charset-run) (simple-array (unsigned-byte 8) (256)))
                %utf8-ascii-u8-table))
(defun %utf8-ascii-u8-table (cr)
  "Build a 256-byte lookup table (#x80 on ASCII match, 0 on miss or >= 128)
from CR's ASCII-LO and ASCII-HI masks, cached by CR identity."
  (declare (type charset-run cr)
           (optimize (speed 3) (safety 0)))
  (or (gethash cr *utf8-ascii-u8-table-cache*)
      (let ((tbl (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
            (lo (cr-ascii-lo cr))
            (hi (cr-ascii-hi cr)))
        (declare (type (unsigned-byte 64) lo hi))
        (dotimes (b 64)
          (when (logbitp b lo)
            (setf (aref tbl b) #x80))
          (when (logbitp b hi)
            (setf (aref tbl (+ b 64)) #x80)))
        (setf (gethash cr *utf8-ascii-u8-table-cache*) tbl))))

(defmacro %swar-pack-u8-lut (tbl sap-expr base-expr)
  `(logior (aref ,tbl (sb-sys:sap-ref-8 ,sap-expr ,base-expr))
           (ash (aref ,tbl (sb-sys:sap-ref-8 ,sap-expr (+ ,base-expr 1))) 8)
           (ash (aref ,tbl (sb-sys:sap-ref-8 ,sap-expr (+ ,base-expr 2))) 16)
           (ash (aref ,tbl (sb-sys:sap-ref-8 ,sap-expr (+ ,base-expr 3))) 24)
           (ash (aref ,tbl (sb-sys:sap-ref-8 ,sap-expr (+ ,base-expr 4))) 32)
           (ash (aref ,tbl (sb-sys:sap-ref-8 ,sap-expr (+ ,base-expr 5))) 40)
           (ash (aref ,tbl (sb-sys:sap-ref-8 ,sap-expr (+ ,base-expr 6))) 48)
           (ash (aref ,tbl (sb-sys:sap-ref-8 ,sap-expr (+ ,base-expr 7))) 56)))

(defun build-subst-spec (regexp replacement &key global-p quiet-p print-p
                                                 (nth 1) (line-delim 10)
                                                 (utf8 t) posix write-file exec-p)
  "Build a SUBST-SPEC from compiled REGEXP and REPLACEMENT string."
  (multiple-value-bind (rep-bytes rep-ops dynamic-p)
      (parse-replacement-template replacement :utf8 utf8 :posix posix)
    (let* ((lit (pure-literal-p regexp line-delim))
           (cr (unless lit (build-charset-run regexp line-delim)))
           (es (unless (or lit cr)
                 (let ((cand (build-eol-suffix regexp line-delim)))
                   (unless (and cand global-p
                                (zerop (length (es-lit cand)))
                                (zerop (es-min-prefix cand)))
                     cand))))
           (wcase (unless lit
                    (%whole-line-case-mode regexp rep-ops dynamic-p quiet-p
                                           print-p utf8 nth write-file exec-p)))
           (rare-a 0)
           (rare-b 0))
      (when lit
        (multiple-value-setq (rare-a rare-b) (rarest-two lit)))
      (make-subst-spec
       :regexp regexp
       :literal (or lit (make-array 0 :element-type '(unsigned-byte 8)))
       :rare-a rare-a
       :rare-b rare-b
       :case-fold (re-case-fold regexp)
       :rep-bytes rep-bytes
       :rep-ops rep-ops
       :global-p (and global-p t)
       :quiet-p (and quiet-p t)
       :print-p (and print-p t)
       :regex-p (null lit)
       :dynamic-rep-p (and dynamic-p t)
       :nth nth
       :line-delim line-delim
       :charset-run cr
       :eol-suffix es
       :whole-line-case wcase
       :write-file write-file
       :exec-p (and exec-p t)))))

;;; Direct ASCII [charset]+ edge-transition substitution engine

(defmacro %run-copy-gap (rep-mode from to)
  "Copy the input bytes FROM..TO, which no match covers, to the output of a
substitution of runs.  With the REP-MODE :EMPTY or :BYTE the output goes to the
buffer OUT-BUF at OUT-POS, and otherwise to the slab SLAB."
  (if (member rep-mode '(:empty :byte))
      `(let ((n (- ,to ,from)))
         (declare (type fixnum n))
         (cond
           ((= n 1)
            (setf (aref out-buf out-pos) (sb-sys:sap-ref-8 in-sap ,from))
            (incf out-pos))
           ((> n 1)
            (sb-kernel:copy-ub8-from-system-area in-sap ,from out-buf out-pos
                                                 n)
            (incf out-pos n))))
      `(slab-append-sap slab in-sap ,from ,to)))

(defmacro %run-toggle (emit-macro rep-mode pos)
  "Start a run at POS if none is going, after copying the gap to it, and end
the run there if one is, with the replacement that the macro EMIT-MACRO writes
for REP-MODE."
  `(if (zerop in-run)
       (progn
         (%run-copy-gap ,rep-mode cursor ,pos)
         (setf run-start ,pos
               in-run 1))
       (progn
         (,emit-macro ,rep-mode run-start ,pos)
         (setf cursor ,pos
               in-run 0))))

(defmacro %run-step-edges/tier (tier emit-macro rep-mode base-pos edges-form)
  "Toggle the run at each position of the lane bits set in EDGES-FORM, counted
from BASE-POS, with the macro EMIT-MACRO for the replacement of REP-MODE."
  (let ((shift (the (integer 0 3) (tier-lane-shift tier))))
    `(let ((edges ,edges-form))
       (declare (type (unsigned-byte 64) edges))
       (loop while (plusp edges)
             do (let ((p (+ ,base-pos (ash (the (mod 64) (ftzcnt edges))
                                           ,(- shift)))))
                  (declare (type fixnum p))
                  (%run-toggle ,emit-macro ,rep-mode p)
                  (setf edges (logand edges (1- edges))))))))

(defmacro %run-step-edges (emit-macro rep-mode base-pos edges-form)
  `(%run-step-edges/tier ,(simd-tier) ,emit-macro ,rep-mode ,base-pos ,edges-form))

(defmacro %with-run-state (rep-mode &body body)
  "Run BODY with the variables of a substitution of runs over the chunk:
I, the CURSOR up to which the input is done, where the RUN-START is, and
whether IN-RUN.  With the REP-MODE :EMPTY or :BYTE the output is written
to a buffer directly, with OUT-POS and OUT-BUF."
  (let ((fast-out (member rep-mode '(:empty :byte))))
    `(let ((i chunk-start)
           (cursor chunk-start)
           (run-start chunk-start)
           (in-run 0)
           ,@(when fast-out
               `((out-pos (slab-len slab))
                 (out-buf (progn
                            (slab-ensure slab (- chunk-end chunk-start))
                            (slab-buf slab))))))
       (declare (type fixnum i cursor run-start)
                (type bit in-run)
                ,@(when fast-out
                    `((type fixnum out-pos)
                      (type ub8-vector out-buf)))
                (ignorable run-start))
       ,@body)))

(defmacro %run-finish (emit-macro rep-mode)
  "End a substitution of runs over the chunk: write the run that is open, or
the input that is left, or hand the chunk on untouched if there was no match.
The macro EMIT-MACRO writes the replacement for REP-MODE."
  `(cond
     ((= in-run 1)
      (,emit-macro ,rep-mode run-start chunk-end)
      ,@(when (member rep-mode '(:empty :byte))
          `((setf (slab-len slab) out-pos))))
     ((= cursor chunk-start)
      (slab-set-passthrough slab in-sap chunk-start chunk-end))
     (t
      (%run-copy-gap ,rep-mode cursor chunk-end)
      ,@(when (member rep-mode '(:empty :byte))
          `((setf (slab-len slab) out-pos))))))

(defmacro %cr-emit-rep (m-start m-end)
  "Write the replacement for the match M-START..M-END to the slab."
  `(if dynamic-rep-p
       (progn
         (setf (aref registers 0) ,m-start
               (aref registers 1) ,m-end)
         (emit-replacement slab in-sap rep-ops registers utf8))
       (slab-append-u8 slab rep-bytes)))

(defmacro %cr-emit-match (rep-mode r-start r-end)
  "Write the replacement for the match R-START..R-END to the output of a
charset run substitution.  REP-MODE says what the replacement is: :EMPTY, one
byte REP0, or :GENERAL."
  (ecase rep-mode
    (:empty nil)
    (:byte `(progn
              (setf (aref out-buf out-pos) rep0)
              (incf out-pos)))
    (:general `(%cr-emit-rep ,r-start ,r-end))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %cr-simd-bindings/tier (tier kind)
    "The bindings of the vectors that the SIMD/SWAR loop for TIER and KIND of a
charset run needs."
    (let ((need-lut (member kind '(:pos-lut :neg-lut))))
      `(,@(when (member kind '(:range :range2 :neg-range))
            `((lo0-v (%broadcast-8/tier ,tier lo0))
              (span0-v (%broadcast-8/tier ,tier span0))
              (zero-v (%broadcast-8/tier ,tier 0))))
        ,@(when (eq kind :range2)
            `((lo1-v (%broadcast-8/tier ,tier lo1))
              (span1-v (%broadcast-8/tier ,tier span1))))
        ,@(when (eq kind :neg-bytes2)
            `((t0 (%broadcast-8/tier ,tier b0))
              (t1 (%broadcast-8/tier ,tier b1))))
        ,@(when (eq kind :neg-range)
            `((delim-v (%broadcast-8/tier ,tier delim))))
        ,@(when need-lut
            (if (eq tier :swar)
                `((u8-tbl (%cr-lut-u8-table
                           (the (simple-array (unsigned-byte 8) (128)) wide)
                           ,(eq kind :neg-lut))))
                `((tables (sb-sys:vector-sap
                           (the (simple-array (unsigned-byte 8) (128)) wide)))
                  (low (%load-8/tier ,tier tables 0))
                  (high (%load-8/tier ,tier tables 64))
                  (nibble (%broadcast-8/tier ,tier 15)))))))))

(defmacro %cr-simd-tail/tier (tier kind rep-mode width wbits)
  "Match the last bytes that do not fill a vector, with an overlapping load
whose mask is cut to the bytes that are left.  The vectors are WIDTH bytes
wide, and the masks WBITS bits."
  (let ((shift (the (integer 0 3) (tier-lane-shift tier))))
    `(when (< i chunk-end)
       (let* ((rem (- chunk-end i))
              (tail-i (- chunk-end ,width))
              (skip (- i tail-i))
              (valid (1- (the (unsigned-byte 64) (ash 1 (ash rem ,shift)))))
              (raw-m (%cr-match-mask/tier ,tier ,kind (%load-8/tier ,tier in-sap tail-i)
                                          lo0-v span0-v lo1-v span1-v
                                          t0 t1 delim-v low high nibble zero-v))
              (m (ash (the (unsigned-byte 64) raw-m) (- (ash skip ,shift))))
              (prev-m (logand (logior (ldb (byte ,wbits 0) (ash m ,(ash 1 shift)))
                                      (ash (the bit in-run) ,(if (= shift 3) 7 0)))
                              valid))
              (edges (logxor m prev-m)))
         (declare (type (integer 1 ,(1- (the fixnum width))) rem skip)
                  (type fixnum tail-i)
                  (type (unsigned-byte 64) valid raw-m m prev-m edges))
         (when (plusp edges)
           (%run-step-edges/tier ,tier %cr-emit-match ,rep-mode i edges))
         (setf i chunk-end)))))

(defmacro %cr-simd-loop/tier (tier kind rep-mode)
  "Go through the input from I with SIMD/SWAR for TIER and KIND of a charset
run, whole words first and then the tail."
  (let ((width (the fixnum (tier-width tier)))
        (wbits (tier-mask-bits tier))
        (shift (the (integer 0 3) (tier-lane-shift tier))))
    (when (plusp width)
      `(when (>= (- chunk-end chunk-start) ,width)
         (,@(if (and (not (eq tier :swar)) (member kind '(:pos-lut :neg-lut)))
                `(sb-sys:with-pinned-objects (wide))
                `(progn))
          (let* (,@(%cr-simd-bindings/tier tier kind))
            ,@(when (member kind '(:range :range2 :neg-range))
                `((declare (ignorable zero-v))))
            (loop while (<= (+ i ,width) chunk-end)
                  do (let* ((m ,(if (and (eq tier :swar) (member kind '(:pos-lut :neg-lut)))
                                    '(%swar-pack-u8-lut u8-tbl in-sap i)
                                    `(%cr-match-mask/tier
                                      ,tier ,kind (%load-8/tier ,tier in-sap i)
                                      lo0-v span0-v lo1-v span1-v
                                      t0 t1 delim-v low high nibble zero-v)))
                            (prev-m (logior (ldb (byte ,wbits 0) (ash m ,(ash 1 shift)))
                                            (ash (the bit in-run) ,(if (= shift 3) 7 0))))
                            (edges (logxor m prev-m)))
                       (declare (type (unsigned-byte ,wbits) m prev-m edges))
                       (when (plusp edges)
                         (%run-step-edges/tier ,tier %cr-emit-match ,rep-mode i edges)))
                     (incf i ,width))
            ,@(unless (eq tier :swar)
                `((%cr-simd-tail/tier ,tier ,kind ,rep-mode ,width ,wbits)))))))))

(defmacro %cr-scalar-loop (kind rep-mode)
  "Go through the input from I one byte at a time for the KIND of a charset
run.  This is for the tail without SIMD and for chunks shorter than a vector."
  `(loop while (< i chunk-end)
         for b of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 in-sap i)
         for hit of-type bit
           = (if (%cr-scalar-match-p
                  ,kind b lo0 hi0 lo1 hi1 b0 b1 delim
                  (the (simple-array (unsigned-byte 8) (128)) wide))
                 1 0)
         do (when (/= hit in-run)
              (%run-toggle %cr-emit-match ,rep-mode i))
            (incf i)))

(defmacro %cr-fused-global/tier (tier kind rep-mode)
  "The substitution of all the runs of the KIND of a charset run in one pass
over the chunk, with the replacement of REP-MODE: :EMPTY, :BYTE or :GENERAL."
  `(%with-run-state ,rep-mode
     (%cr-simd-loop/tier ,tier ,kind ,rep-mode)
     (%cr-scalar-loop ,kind ,rep-mode)
     (%run-finish %cr-emit-match ,rep-mode)))

(defmacro %cr-swar-syntax-scalar-hit-p (syntax-mode b)
  (ecase syntax-mode
    (:word      `(and (/= ,b delim) (word-code-p ,b nil)))
    (:not-word  `(and (/= ,b delim) (not (word-code-p ,b nil))))
    (:space     `(and (/= ,b delim) (space-code-p ,b nil)))
    (:not-space `(and (/= ,b delim) (not (space-code-p ,b nil))))))

(defmacro %cr-swar-syntax-fused (syntax-mode rep-mode)
  `(%with-run-state ,rep-mode
     (when (>= (- chunk-end chunk-start) 8)
       (let ((delim-v (%broadcast-8/tier :swar delim)))
         (declare (type (unsigned-byte 64) delim-v))
         (loop while (<= (+ i 8) chunk-end)
               do (let* ((m (%swar-utf8-syntax-ascii-mask
                             ,syntax-mode (sb-sys:sap-ref-64 in-sap i) delim-v))
                         (prev-m (logior (ldb (byte 64 0) (ash m 8))
                                         (ash (the bit in-run) 7)))
                         (edges (logxor m prev-m)))
                    (declare (type (unsigned-byte 64) m prev-m edges))
                    (when (plusp edges)
                      (%run-step-edges/tier :swar %cr-emit-match ,rep-mode i edges)))
                  (incf i 8))))
     (loop while (< i chunk-end)
           for b of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 in-sap i)
           for hit of-type bit = (if (%cr-swar-syntax-scalar-hit-p ,syntax-mode b) 1 0)
           do (when (/= hit in-run)
                (%run-toggle %cr-emit-match ,rep-mode i))
              (incf i))
     (%run-finish %cr-emit-match ,rep-mode)))

(defmacro %define-sed-subst-cr-swar-syntax ()
  (when (member :swar (compiled-tiers))
    (let ((pkg (symbol-package '%sed-subst-cr-fused))
          (syns '(:word :not-word :space :not-space)))
      `(progn
         ,@(loop for rep-mode in '(:empty :byte :general)
                 for sub-name = (intern (format nil "%SED-SUBST-CR-SWAR-SYNTAX-~A"
                                                (symbol-name rep-mode))
                                        pkg)
                 append
                 (loop for syn in syns
                       for leaf-name = (intern (format nil "%SED-SUBST-CR-SWAR-SYNTAX-~A-~A"
                                                       (symbol-name syn)
                                                       (symbol-name rep-mode))
                                               pkg)
                       collect
                       `(defun ,leaf-name (in-sap chunk-start chunk-end slab registers
                                           dynamic-rep-p utf8 rep-bytes rep0 rep-ops delim)
                          (declare (type sb-sys:system-area-pointer in-sap)
                                   (type fixnum chunk-start chunk-end)
                                   (type out-slab slab)
                                   (type fixnum-vector registers)
                                   (type ub8-vector rep-bytes)
                                   (type (unsigned-byte 8) rep0 delim)
                                   (type simple-vector rep-ops)
                                   (ignorable registers dynamic-rep-p utf8 rep-bytes rep0 rep-ops)
                                   (optimize (speed 3) (safety 0) (debug 0)))
                          (%cr-swar-syntax-fused ,syn ,rep-mode)))
                 collect
                 `(defun ,sub-name (syn in-sap chunk-start chunk-end slab registers
                                    dynamic-rep-p utf8 rep-bytes rep0 rep-ops delim)
                    (declare (type keyword syn)
                             (type sb-sys:system-area-pointer in-sap)
                             (type fixnum chunk-start chunk-end)
                             (type out-slab slab)
                             (type fixnum-vector registers)
                             (type ub8-vector rep-bytes)
                             (type (unsigned-byte 8) rep0 delim)
                             (type simple-vector rep-ops)
                             (optimize (speed 3) (safety 0) (debug 0)))
                    (ecase syn
                      ,@(loop for syn in syns
                              for leaf-name = (intern (format nil "%SED-SUBST-CR-SWAR-SYNTAX-~A-~A"
                                                              (symbol-name syn)
                                                              (symbol-name rep-mode))
                                                      pkg)
                              collect `(,syn (,leaf-name in-sap chunk-start chunk-end slab registers
                                                         dynamic-rep-p utf8 rep-bytes rep0 rep-ops delim))))))
         (defun %sed-subst-cr-swar-syntax (syn in-sap chunk-start chunk-end slab registers
                                           dynamic-rep-p utf8 rep-bytes rep-len rep0 rep-ops
                                           delim)
           (declare (type keyword syn)
                    (type sb-sys:system-area-pointer in-sap)
                    (type fixnum chunk-start chunk-end rep-len)
                    (type out-slab slab)
                    (type fixnum-vector registers)
                    (type ub8-vector rep-bytes)
                    (type (unsigned-byte 8) rep0 delim)
                    (type simple-vector rep-ops)
                    (optimize (speed 3) (safety 0) (debug 0)))
           (cond
             ((and (not dynamic-rep-p) (= rep-len 0))
              (%sed-subst-cr-swar-syntax-empty syn in-sap chunk-start chunk-end slab registers
                                               dynamic-rep-p utf8 rep-bytes rep0 rep-ops delim))
             ((and (not dynamic-rep-p) (= rep-len 1))
              (%sed-subst-cr-swar-syntax-byte syn in-sap chunk-start chunk-end slab registers
                                              dynamic-rep-p utf8 rep-bytes rep0 rep-ops delim))
             (t
              (%sed-subst-cr-swar-syntax-general syn in-sap chunk-start chunk-end slab registers
                                                 dynamic-rep-p utf8 rep-bytes rep0 rep-ops delim))))))))

(%define-sed-subst-cr-swar-syntax)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %cr-tier-kinds (tier)
    (declare (ignore tier))
    '(:range :range2 :pos-lut :neg-bytes2 :neg-range :neg-lut))

  (defun %cr-leaf-name (kind rep-mode tier)
    (intern (format nil "%SED-SUBST-CR-FUSED-~A-~A/~A"
                    (symbol-name kind)
                    (symbol-name rep-mode)
                    (symbol-name tier))
            (symbol-package '%sed-subst-cr-fused))))

(defmacro %define-sed-subst-cr-fused-tiers ()
  (let ((pkg (symbol-package '%sed-subst-cr-fused)))
    `(progn
       (declaim (ftype function ,(%tier-fn-name '%sed-subst-cr-fused :scalar)))
       ,@(loop for tier in (compiled-tiers)
               for kinds = (%cr-tier-kinds tier)
               append
               (loop for rep-mode in '(:empty :byte :general)
                     for sub-name = (intern (format nil "%SED-SUBST-CR-FUSED-~A/~A"
                                                    (symbol-name rep-mode)
                                                    (symbol-name tier))
                                            pkg)
                     append
                     (loop for kind in kinds
                           for leaf-name = (%cr-leaf-name kind rep-mode tier)
                           collect
                           `(defun ,leaf-name (in-sap chunk-start chunk-end slab registers
                                               dynamic-rep-p utf8 rep-bytes rep0 rep-ops
                                               lo0 span0 hi0 lo1 span1 hi1 b0 b1 delim wide)
                              (declare (type sb-sys:system-area-pointer in-sap)
                                       (type fixnum chunk-start chunk-end hi0 hi1)
                                       (type out-slab slab)
                                       (type fixnum-vector registers)
                                       (type ub8-vector rep-bytes)
                                       (type (unsigned-byte 8) rep0 lo0 span0 lo1 span1 b0 b1 delim)
                                       (type simple-vector rep-ops)
                                       (ignorable registers dynamic-rep-p utf8 rep-bytes rep0 rep-ops
                                                  lo0 span0 hi0 lo1 span1 hi1 b0 b1 delim wide)
                                       (optimize (speed 3) (safety 0) (debug 0)))
                              (%cr-fused-global/tier ,tier ,kind ,rep-mode)))
                     collect
                     `(defun ,sub-name (cr in-sap chunk-start chunk-end slab registers
                                        dynamic-rep-p utf8 rep-bytes rep0 rep-ops
                                        lo0 span0 hi0 lo1 span1 hi1 b0 b1 delim wide)
                        (declare (type charset-run cr)
                                 (type sb-sys:system-area-pointer in-sap)
                                 (type fixnum chunk-start chunk-end hi0 hi1)
                                 (type out-slab slab)
                                 (type fixnum-vector registers)
                                 (type ub8-vector rep-bytes)
                                 (type (unsigned-byte 8) rep0 lo0 span0 lo1 span1 b0 b1 delim)
                                 (type simple-vector rep-ops)
                                 (optimize (speed 3) (safety 0) (debug 0)))
                        (ecase (cr-kind cr)
                          ,@(loop for kind in kinds
                                  collect `(,kind (,(%cr-leaf-name kind rep-mode tier)
                                                   in-sap chunk-start chunk-end slab registers
                                                   dynamic-rep-p utf8 rep-bytes rep0 rep-ops
                                                   lo0 span0 hi0 lo1 span1 hi1 b0 b1 delim wide))))))
               collect
               (let ((fn-name (%tier-fn-name '%sed-subst-cr-fused tier))
                     (f-empty (intern (format nil "%SED-SUBST-CR-FUSED-EMPTY/~A"
                                              (symbol-name tier))
                                      pkg))
                     (f-byte (intern (format nil "%SED-SUBST-CR-FUSED-BYTE/~A"
                                             (symbol-name tier))
                                     pkg))
                     (f-gen (intern (format nil "%SED-SUBST-CR-FUSED-GENERAL/~A"
                                            (symbol-name tier))
                                    pkg)))
                 `(defun ,fn-name (cr in-sap chunk-start chunk-end slab registers
                                   dynamic-rep-p utf8 rep-bytes rep-len rep0 rep-ops
                                   lo0 span0 hi0 lo1 span1 hi1 b0 b1 delim wide)
                    (declare (type charset-run cr)
                             (type sb-sys:system-area-pointer in-sap)
                             (type fixnum chunk-start chunk-end rep-len hi0 hi1)
                             (type out-slab slab)
                             (type fixnum-vector registers)
                             (type ub8-vector rep-bytes)
                             (type (unsigned-byte 8) rep0 lo0 span0 lo1 span1 b0 b1 delim)
                             (type simple-vector rep-ops)
                             (optimize (speed 3) (safety 0) (debug 0)))
                    ,@(when (eq tier :swar)
                        `((let ((syn (cr-swar-syntax cr)))
                            (when syn
                              (return-from ,fn-name
                                (%sed-subst-cr-swar-syntax
                                 syn in-sap chunk-start chunk-end slab registers
                                 dynamic-rep-p utf8 rep-bytes rep-len rep0 rep-ops delim))))))
                    (cond
                      ((and (not dynamic-rep-p) (= rep-len 0))
                       (,f-empty cr in-sap chunk-start chunk-end slab registers
                                 dynamic-rep-p utf8 rep-bytes rep0 rep-ops
                                 lo0 span0 hi0 lo1 span1 hi1 b0 b1 delim wide))
                      ((and (not dynamic-rep-p) (= rep-len 1))
                       (,f-byte cr in-sap chunk-start chunk-end slab registers
                                dynamic-rep-p utf8 rep-bytes rep0 rep-ops
                                lo0 span0 hi0 lo1 span1 hi1 b0 b1 delim wide))
                      (t
                       (,f-gen cr in-sap chunk-start chunk-end slab registers
                               dynamic-rep-p utf8 rep-bytes rep0 rep-ops
                               lo0 span0 hi0 lo1 span1 hi1 b0 b1 delim wide)))))))))

(%define-sed-subst-cr-fused-tiers)

(define-tiered-dispatch %sed-subst-cr-fused
    (cr in-sap chunk-start chunk-end slab registers dynamic-rep-p utf8
     rep-bytes rep-len rep0 rep-ops lo0 span0 hi0 lo1 span1 hi1 b0 b1 delim wide)
  :declarations ((declare (type charset-run cr)
                          (type sb-sys:system-area-pointer in-sap)
                          (type fixnum chunk-start chunk-end rep-len hi0 hi1)
                          (type out-slab slab)
                          (type fixnum-vector registers)
                          (type ub8-vector rep-bytes)
                          (type (unsigned-byte 8) rep0 lo0 span0 lo1 span1 b0 b1 delim)
                          (type simple-vector rep-ops))))

(defmacro %cr-subst-first-in-lines ()
  "Replace the first run of the charset run CR in each line of the chunk."
  `(let ((pos chunk-start)
         (cursor chunk-start))
     (declare (type fixnum pos cursor))
     (loop
       (let ((hit (simd-find-charset-run-start-sap in-sap pos chunk-end cr)))
         (declare (type fixnum hit))
         (when (< hit 0)
           (if (= cursor chunk-start)
               (slab-set-passthrough slab in-sap chunk-start chunk-end)
               (slab-append-sap slab in-sap cursor chunk-end))
           (return))
         (let* ((run-end (simd-find-charset-run-end-sap
                          in-sap (1+ hit) chunk-end cr))
                (nl (simd-find-u8-sap-forward in-sap run-end chunk-end delim)))
           (declare (type fixnum run-end nl))
           (slab-append-sap slab in-sap cursor hit)
           (%cr-emit-rep hit run-end)
           (setf cursor run-end)
           (if (< nl 0)
               (progn
                 (slab-append-sap slab in-sap cursor chunk-end)
                 (return))
               (setf pos (1+ nl))))))))

(defmacro %cr-subst-matching-lines ()
  "Replace the first run, or with GLOBAL-P every run, of the charset run CR in
each line of the chunk that has one, and leave out the lines that have none."
  `(loop with pos of-type fixnum = chunk-start
         while (< pos chunk-end)
         for hit of-type fixnum
           = (simd-find-charset-run-start-sap in-sap pos chunk-end cr)
         while (>= hit 0)
         do (let* ((prev-nl (simd-find-u8-sap-backward
                             in-sap chunk-start hit delim))
                   (line-start (if (< prev-nl 0) chunk-start (1+ prev-nl)))
                   (run-end (simd-find-charset-run-end-sap
                             in-sap (1+ hit) chunk-end cr))
                   (nl (simd-find-u8-sap-forward in-sap run-end chunk-end
                                                 delim))
                   (line-content-end (if (< nl 0) chunk-end nl))
                   (line-end (if (< nl 0) chunk-end (1+ nl)))
                   (cursor run-end))
              (declare (type fixnum prev-nl line-start run-end nl
                             line-content-end line-end cursor))
              (slab-append-sap slab in-sap line-start hit)
              (%cr-emit-rep hit run-end)
              (when global-p
                (loop while (< cursor line-content-end)
                      for next-hit of-type fixnum
                        = (simd-find-charset-run-start-sap
                           in-sap cursor line-content-end cr)
                      while (>= next-hit 0)
                      do (let ((next-end (simd-find-charset-run-end-sap
                                          in-sap (1+ next-hit)
                                          line-content-end cr)))
                           (declare (type fixnum next-end))
                           (slab-append-sap slab in-sap cursor next-hit)
                           (%cr-emit-rep next-hit next-end)
                           (setf cursor next-end))))
              (slab-append-sap slab in-sap cursor line-end)
              (setf pos line-end))))

(defun sed-subst-charset-run-chunk (spec cr in-sap chunk-start chunk-end slab
                                    registers)
  "Substitute the replacement of SPEC for the runs of the charset run CR, a
[charset]+ that SIMD can find, in the chunk CHUNK-START..CHUNK-END of the
memory at IN-SAP, and add the result to SLAB.  REGISTERS holds the match for a
replacement that has to look at it."
  (declare (type subst-spec spec)
           (type charset-run cr)
           (type sb-sys:system-area-pointer in-sap)
           (type fixnum chunk-start chunk-end)
           (type out-slab slab)
           (type fixnum-vector registers)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let* ((global-p (sspec-global-p spec))
         (quiet-p (sspec-quiet-p spec))
         (dynamic-rep-p (sspec-dynamic-rep-p spec))
         (utf8 (and (sspec-regexp spec) (re-utf8 (sspec-regexp spec))))
         (rep-bytes (sspec-rep-bytes spec))
         (rep-len (length rep-bytes))
         (rep0 (if (plusp rep-len) (aref rep-bytes 0) 0))
         (rep-ops (sspec-rep-ops spec))
         (lo0 (cr-lo0 cr))
         (span0 (cr-span0 cr))
         (hi0 (+ lo0 span0))
         (lo1 (cr-lo1 cr))
         (span1 (cr-span1 cr))
         (hi1 (+ lo1 span1))
         (b0 (cr-b0 cr))
         (b1 (cr-b1 cr))
         (delim (cr-delim cr))
         (wide (cr-lut-wide cr)))
    (declare (type ub8-vector rep-bytes)
             (type fixnum rep-len hi0 hi1)
             (type (unsigned-byte 8) rep0 lo0 span0 lo1 span1 b0 b1 delim)
             (type simple-vector rep-ops)
             (ignorable utf8 rep0 rep-ops lo0 span0 hi0 lo1 span1 hi1 b0 b1
                        delim wide))
    (cond
      ((and global-p (not quiet-p))
       (%sed-subst-cr-fused cr in-sap chunk-start chunk-end slab registers
                            dynamic-rep-p utf8 rep-bytes rep-len rep0 rep-ops
                            lo0 span0 hi0 lo1 span1 hi1 b0 b1 delim wide))
      ((and (not global-p) (not quiet-p))
       (%cr-subst-first-in-lines))
      (t
       (%cr-subst-matching-lines)))))

(defmacro %utf8-emit-match (rep-mode r-start r-end)
  "Write the replacement for the match R-START..R-END to the output of a UTF-8
syntax substitution.  REP-MODE says what the replacement is: :EMPTY, one byte
REP0, or :GENERAL, which is REP-BYTES or, if DYNAMIC-REP-P, what REP-OPS makes
of the match."
  (ecase rep-mode
    (:empty nil)
    (:byte `(progn
              (setf (aref out-buf out-pos) rep0)
              (incf out-pos)))
    (:general `(if dynamic-rep-p
                   (progn
                     (setf (aref registers 0) ,r-start
                           (aref registers 1) ,r-end)
                     (emit-replacement slab in-sap rep-ops registers t))
                   (slab-append-u8 slab rep-bytes)))))

(defmacro %utf8-nonascii-hit-p (syntax-mode cp)
  "Say whether the code point CP, which is not ASCII, belongs to the runs of
SYNTAX-MODE: :WORD, :SPACE, :CLASSES by CLASS-MASK, or the others' negation."
  (ecase syntax-mode
    (:word `(word-code-p ,cp))
    (:not-word `(not (word-code-p ,cp)))
    (:space `(space-code-p ,cp))
    (:not-space `(not (space-code-p ,cp)))
    (:classes `(charset-in-classes-p class-mask ,cp))
    (:not-classes `(not (charset-in-classes-p class-mask ,cp)))))



(defmacro %utf8-step-scalar-until (syntax-mode rep-mode stop-pos)
  "Advance I to STOP-POS one character at a time, toggling the run where a
character is in the runs of SYNTAX-MODE and the one before it is not, or the
other way round."
  `(loop while (< i ,stop-pos)
         do (let ((b (sb-sys:sap-ref-8 in-sap i)))
              (declare (type (unsigned-byte 8) b))
              (if (< b 128)
                  (let ((hit (if (if (< b 64)
                                     (logbitp b ascii-lo)
                                     (logbitp (- b 64) ascii-hi))
                                 1 0)))
                    (declare (type bit hit))
                    (when (/= hit in-run)
                      (%run-toggle %utf8-emit-match ,rep-mode i))
                    (incf i))
                  (multiple-value-bind (cp next-i)
                      (utf8-decode-sap in-sap i chunk-end)
                    (declare (type fixnum cp next-i))
                    (let ((hit (if (%utf8-nonascii-hit-p ,syntax-mode cp)
                                   1 0)))
                      (declare (type bit hit))
                      (when (/= hit in-run)
                        (%run-toggle %utf8-emit-match ,rep-mode i)))
                    (setf i next-i))))))

(defmacro %utf8-simd-loop/tier (tier syntax-mode rep-mode)
  "Go through whole vectors/words of the input from I with SIMD/SWAR, as long
as there are any, and let the scalar code take blocks that have a non-ASCII
byte."
  (let ((width (the fixnum (tier-width tier)))
        (wbits (tier-mask-bits tier)))
    (ecase tier
      ((:avx512 :avx2)
       `(when (>= (- chunk-end chunk-start) ,width)
          (sb-sys:with-pinned-objects (wide)
            (let* ((tables (sb-sys:vector-sap wide))
                   (low (%load-8/tier ,tier tables 0))
                   (high (%load-8/tier ,tier tables 64))
                   (nibble (%broadcast-8/tier ,tier 15)))
              (loop while (<= (+ i ,width) chunk-end)
                    do (let* ((v (%load-8/tier ,tier in-sap i))
                              (nonascii (%nonascii-mask-8/tier ,tier v)))
                         (declare (type (unsigned-byte ,wbits) nonascii))
                         (if (zerop nonascii)
                             (let* ((m (%lut-mask/tier ,tier v low high nibble))
                                    (prev-m (logior (ldb (byte ,wbits 0)
                                                         (ash m 1))
                                                    in-run))
                                    (edges (logxor m prev-m)))
                               (declare (type (unsigned-byte ,wbits)
                                              m prev-m edges))
                               (when (plusp edges)
                                 (%run-step-edges/tier ,tier %utf8-emit-match ,rep-mode
                                                       i edges))
                               (incf i ,width))
                             (let ((block-end (+ i ,width)))
                               (declare (type fixnum block-end))
                               (%utf8-step-scalar-until
                                ,syntax-mode ,rep-mode block-end)))))))))
      (:swar
       (if (member syntax-mode '(:classes :not-classes))
           `(when (>= (- chunk-end chunk-start) 8)
              (let ((ascii-tbl (%utf8-ascii-u8-table cr)))
                (declare (type (simple-array (unsigned-byte 8) (256)) ascii-tbl))
                (loop while (<= (+ i 8) chunk-end)
                      do (let ((v (sb-sys:sap-ref-64 in-sap i)))
                           (declare (type (unsigned-byte 64) v))
                           (if (zerop (%nonascii-mask-8/tier :swar v))
                               (let* ((m (%swar-pack-u8-lut ascii-tbl in-sap i))
                                      (prev-m (logior (ldb (byte 64 0) (ash m 8))
                                                      (ash (the bit in-run) 7)))
                                      (edges (logxor m prev-m)))
                                 (declare (type (unsigned-byte 64) m prev-m edges))
                                 (when (plusp edges)
                                   (%run-step-edges/tier :swar %utf8-emit-match ,rep-mode
                                                         i edges))
                                 (incf i 8))
                               (let ((block-end (+ i 8)))
                                 (declare (type fixnum block-end))
                                 (%utf8-step-scalar-until
                                  ,syntax-mode ,rep-mode block-end)))))))
           `(when (>= (- chunk-end chunk-start) 8)
              (let ((delim-v (%broadcast-8/tier :swar delim)))
                (declare (type (unsigned-byte 64) delim-v))
                (loop while (<= (+ i 8) chunk-end)
                      do (let ((v (sb-sys:sap-ref-64 in-sap i)))
                           (declare (type (unsigned-byte 64) v))
                           (if (zerop (%nonascii-mask-8/tier :swar v))
                               (let* ((m (%swar-utf8-syntax-ascii-mask ,syntax-mode v delim-v))
                                      (prev-m (logior (ldb (byte 64 0) (ash m 8))
                                                      (ash (the bit in-run) 7)))
                                      (edges (logxor m prev-m)))
                                 (declare (type (unsigned-byte 64) m prev-m edges))
                                 (when (plusp edges)
                                   (%run-step-edges/tier :swar %utf8-emit-match ,rep-mode
                                                         i edges))
                                 (incf i 8))
                               (let ((block-end (+ i 8)))
                                 (declare (type fixnum block-end))
                                 (%utf8-step-scalar-until
                                  ,syntax-mode ,rep-mode block-end)))))))))
      (:scalar nil))))

(defmacro %utf8-syntax-loop/tier (tier syntax-mode rep-mode)
  "The substitution of the runs of SYNTAX-MODE over the chunk, with the
replacement of REP-MODE, one of :EMPTY, :BYTE and :GENERAL.  With the first
two the output is written to a buffer directly."
  `(%with-run-state ,rep-mode
     (%utf8-simd-loop/tier ,tier ,syntax-mode ,rep-mode)
     (%utf8-step-scalar-until ,syntax-mode ,rep-mode chunk-end)
     (%run-finish %utf8-emit-match ,rep-mode)))

(defmacro %utf8-dispatch-syntax/tier (tier rep-mode)
  "Choose the loop for the syntax of the run CR by REP-MODE."
  `(ecase (cr-utf8-syntax cr)
     (:word (%utf8-syntax-loop/tier ,tier :word ,rep-mode))
     (:not-word (%utf8-syntax-loop/tier ,tier :not-word ,rep-mode))
     (:space (%utf8-syntax-loop/tier ,tier :space ,rep-mode))
     (:not-space (%utf8-syntax-loop/tier ,tier :not-space ,rep-mode))
     (:classes (%utf8-syntax-loop/tier ,tier :classes ,rep-mode))
     (:not-classes (%utf8-syntax-loop/tier ,tier :not-classes ,rep-mode))))

(defmacro %define-sed-subst-utf8-syntax-tiers ()
  (let* ((pkg (symbol-package 'sed-subst-utf8-syntax-chunk))
         (modes '(:word :not-word :space :not-space :classes :not-classes))
         (rep-modes '(:empty :byte :general)))
    (flet ((mode-fn (tier rep-mode syn)
             (intern (format nil "%SED-SUBST-UTF8-~A-~A/~A"
                             (symbol-name syn)
                             (symbol-name rep-mode)
                             (symbol-name tier))
                     pkg))
           (rep-fn (tier rep-mode)
             (intern (format nil "%SED-SUBST-UTF8-~A/~A"
                             (symbol-name rep-mode)
                             (symbol-name tier))
                     pkg)))
      `(progn
         ,@(loop for tier in (compiled-tiers)
                 append
                 (loop for rep-mode in rep-modes
                       append
                       (loop for syn in modes
                             collect
                             `(defun ,(mode-fn tier rep-mode syn)
                                  (cr in-sap chunk-start chunk-end slab registers
                                   dynamic-rep-p rep-bytes rep0 rep-ops
                                   wide ascii-lo ascii-hi class-mask delim)
                                (declare (type charset-run cr)
                                         (type sb-sys:system-area-pointer in-sap)
                                         (type fixnum chunk-start chunk-end class-mask)
                                         (type out-slab slab)
                                         (type fixnum-vector registers)
                                         (type ub8-vector rep-bytes)
                                         (type (unsigned-byte 8) rep0 delim)
                                         (type simple-vector rep-ops)
                                         (type (simple-array (unsigned-byte 8) (128)) wide)
                                         (type (unsigned-byte 64) ascii-lo ascii-hi)
                                         (ignorable cr dynamic-rep-p rep-bytes rep0 rep-ops
                                                    wide class-mask delim)
                                         (optimize (speed 3) (safety 0) (debug 0)))
                                (%utf8-syntax-loop/tier ,tier ,syn ,rep-mode)))))
         ,@(loop for tier in (compiled-tiers)
                 append
                 (loop for rep-mode in rep-modes
                       collect
                       `(defun ,(rep-fn tier rep-mode)
                            (cr in-sap chunk-start chunk-end slab registers
                             dynamic-rep-p rep-bytes rep0 rep-ops
                             wide ascii-lo ascii-hi class-mask delim)
                          (declare (type charset-run cr)
                                   (type sb-sys:system-area-pointer in-sap)
                                   (type fixnum chunk-start chunk-end class-mask)
                                   (type out-slab slab)
                                   (type fixnum-vector registers)
                                   (type ub8-vector rep-bytes)
                                   (type (unsigned-byte 8) rep0 delim)
                                   (type simple-vector rep-ops)
                                   (type (simple-array (unsigned-byte 8) (128)) wide)
                                   (type (unsigned-byte 64) ascii-lo ascii-hi)
                                   (optimize (speed 3) (safety 0) (debug 0)))
                          (ecase (cr-utf8-syntax cr)
                            ,@(loop for syn in modes
                                    collect `(,syn (,(mode-fn tier rep-mode syn)
                                                    cr in-sap chunk-start chunk-end slab registers
                                                    dynamic-rep-p rep-bytes rep0 rep-ops
                                                    wide ascii-lo ascii-hi class-mask delim)))))))
         ,@(loop for tier in (compiled-tiers)
                 for fn-name = (%tier-fn-name 'sed-subst-utf8-syntax-chunk tier)
                 collect
                 `(defun ,fn-name (spec cr in-sap chunk-start chunk-end slab registers)
                    (declare (type subst-spec spec)
                             (type charset-run cr)
                             (type sb-sys:system-area-pointer in-sap)
                             (type fixnum chunk-start chunk-end)
                             (type out-slab slab)
                             (type fixnum-vector registers)
                             (optimize (speed 3) (safety 0) (debug 0)))
                    (let* ((dynamic-rep-p (sspec-dynamic-rep-p spec))
                           (rep-bytes (sspec-rep-bytes spec))
                           (rep-len (length rep-bytes))
                           (rep0 (if (plusp rep-len) (aref rep-bytes 0) 0))
                           (rep-ops (sspec-rep-ops spec))
                           (wide (the (simple-array (unsigned-byte 8) (128)) (cr-lut-wide cr)))
                           (ascii-lo (cr-ascii-lo cr))
                           (ascii-hi (cr-ascii-hi cr))
                           (class-mask (cr-class-mask cr))
                           (delim (cr-delim cr)))
                      (declare (type ub8-vector rep-bytes)
                               (type fixnum class-mask rep-len)
                               (type (unsigned-byte 8) rep0 delim)
                               (type simple-vector rep-ops)
                               (type (unsigned-byte 64) ascii-lo ascii-hi))
                      (cond
                        ((and (not dynamic-rep-p) (= rep-len 0))
                         (,(rep-fn tier :empty) cr in-sap chunk-start chunk-end slab registers
                                                dynamic-rep-p rep-bytes rep0 rep-ops
                                                wide ascii-lo ascii-hi class-mask delim))
                        ((and (not dynamic-rep-p) (= rep-len 1))
                         (,(rep-fn tier :byte) cr in-sap chunk-start chunk-end slab registers
                                               dynamic-rep-p rep-bytes rep0 rep-ops
                                               wide ascii-lo ascii-hi class-mask delim))
                        (t
                         (,(rep-fn tier :general) cr in-sap chunk-start chunk-end slab registers
                                                  dynamic-rep-p rep-bytes rep0 rep-ops
                                                  wide ascii-lo ascii-hi class-mask delim))))))))))

(%define-sed-subst-utf8-syntax-tiers)

(define-tiered-dispatch sed-subst-utf8-syntax-chunk
    (spec cr in-sap chunk-start chunk-end slab registers)
  :doc "Substitute the replacement of SPEC for the runs of characters of the syntax
of CR, which is \\w+, \\W+, \\s+, \\S+ or a set of classes like [[:alpha:]]+,
in the chunk CHUNK-START..CHUNK-END of the memory at IN-SAP, and add the result
to SLAB.  ASCII is done with SIMD/SWAR, and the rest by code point.  REGISTERS holds
the match for a replacement that has to look at it."
  :declarations ((declare (type subst-spec spec)
                          (type charset-run cr)
                          (type sb-sys:system-area-pointer in-sap)
                          (type fixnum chunk-start chunk-end)
                          (type out-slab slab)
                          (type fixnum-vector registers))))
;;; 16-way specialized substitution chunk engine

(declaim (inline %match-cand-in-sap))
(defun %match-cand-in-sap (regexp jit-sap jit-pf-sap jit-pf-skip sap cand
                           line-start line-content-end registers regs-sap)
  "Match REGEXP at prefilter candidate CAND in SAP[LINE-START..LINE-CONTENT-END),
entering via JIT-PF-SAP (past JIT-PF-SKIP) or JIT-SAP when non-NIL.
Returns >= 0 on match, -1 on miss, or -(p + 3) <= -3 on JIT fail-skip."
  (declare (type compiled-regexp regexp)
           (type (or null sb-sys:system-area-pointer) jit-sap jit-pf-sap)
           (type fixnum jit-pf-skip cand line-start line-content-end)
           (type sb-sys:system-area-pointer sap regs-sap)
           (type fixnum-vector registers)
           (optimize (speed 3) (safety 0)))
  #+x86-64
  (cond
    (jit-pf-sap
     (let ((after-pf (+ cand jit-pf-skip)))
       (declare (type fixnum after-pf))
       (if (<= after-pf line-content-end)
           (let ((r (%call-regex-jit jit-pf-sap sap after-pf
                                     line-start line-content-end
                                     line-content-end regs-sap)))
             (declare (type fixnum r))
             (cond
               ((= r -2)
                (%match-sap regexp sap cand
                              line-start line-content-end
                              line-content-end registers))
               ((>= r 0)
                (setf (aref registers 0) cand
                      (aref registers 1) r)
                r)
               (t -1)))
           -1)))
    (jit-sap
     (let ((r (%call-regex-jit jit-sap sap cand
                               line-start line-content-end
                               line-content-end regs-sap)))
       (declare (type fixnum r))
       (cond
         ((= r -2)
          (%match-sap regexp sap cand
                        line-start line-content-end
                        line-content-end registers))
         ((>= r 0)
          (setf (aref registers 0) cand
                (aref registers 1) r)
          r)
         (t r))))
    (t
     (%match-sap regexp sap cand
                   line-start line-content-end
                   line-content-end registers)))
  #-x86-64
  (%match-sap regexp sap cand
                line-start line-content-end
                line-content-end registers))

(defmacro do-delimiter-masks/tier (tier (mask base) (sap i end delim) &body body)
  "Run BODY with MASK a lane mask of where the byte DELIM is in the vector/word
of the memory at the SAP that begins at BASE, for each whole vector/word from
the variable I to END.  I is advanced to where they end."
  (let ((width (the fixnum (tier-width tier)))
        (delim-v (gensym "DELIM-V")))
    (when (plusp width)
      `(when (>= (- ,end ,i) ,width)
         (let ((,delim-v (%broadcast-8/tier ,tier ,delim)))
           (loop while (<= (+ ,i ,width) ,end)
                 do (let ((,mask (the (unsigned-byte 64)
                                      (%mask-8=/tier ,tier (%load-8/tier ,tier ,sap ,i)
                                                     ,delim-v)))
                          (,base ,i))
                      (declare (type (unsigned-byte 64) ,mask)
                               (type fixnum ,base))
                      ,@body)
                    (incf ,i ,width)))))))

(defmacro do-delimiter-masks ((mask base) (sap i end delim) &body body)
  `(do-delimiter-masks/tier ,(simd-tier) (,mask ,base) (,sap ,i ,end ,delim) ,@body))

(defmacro do-delimiters/tier (tier (pos sap i end delim) &body body)
  "Run BODY with POS bound to each position of the byte DELIM in the memory at
the SAP from the variable I to END, in order.  I is advanced to END.  The
bytes are searched a vector/word at a time for TIER."
  (let ((shift (the (integer 0 3) (tier-lane-shift tier)))
        (mask (gensym "M"))
        (base (gensym "BASE")))
    `(progn
       (do-delimiter-masks/tier ,tier (,mask ,base) (,sap ,i ,end ,delim)
         (loop while (plusp ,mask)
               do (let ((,pos (+ ,base (ash (the (mod 64) (ftzcnt ,mask))
                                            ,(- shift)))))
                    (declare (type fixnum ,pos))
                    ,@body
                    (setf ,mask (logand ,mask (1- ,mask))))))
       (loop while (< ,i ,end)
             do (when (= (sb-sys:sap-ref-8 ,sap ,i) ,delim)
                  (let ((,pos ,i))
                    (declare (type fixnum ,pos))
                    ,@body))
                (incf ,i)))))

(defmacro do-delimiters ((pos sap i end delim) &body body)
  `(do-delimiters/tier ,(simd-tier) (,pos ,sap ,i ,end ,delim) ,@body))

(declaim (inline %eol-in-cs-p %eol-lit-match-p %eol-match-start %eol-replace))
(defun %eol-in-cs-p (b cs-lo cs-hi)
  "True if the byte B is in the character set of an EOL suffix, which is
the bits CS-LO for the bytes 0 to 63 and CS-HI for 64 to 127."
  (declare (type (unsigned-byte 8) b)
           (type (unsigned-byte 64) cs-lo cs-hi))
  (cond ((< b 64) (logbitp b cs-lo))
        ((< b 128) (logbitp (- b 64) cs-hi))
        (t nil)))

(defun %eol-lit-match-p (in-sap at lit lit-len lit0 case-fold)
  "True if the literal LIT, LIT-LEN bytes long and starting with LIT0, is at the
index AT of the memory at IN-SAP.  CASE-FOLD ignores the case."
  (declare (type sb-sys:system-area-pointer in-sap)
           (type fixnum at lit-len)
           (type ub8-vector lit)
           (type (unsigned-byte 8) lit0))
  (cond
    ((zerop lit-len) t)
    ((= lit-len 1)
     (let ((b (sb-sys:sap-ref-8 in-sap at)))
       (declare (type (unsigned-byte 8) b))
       (if case-fold
           (= (if (<= 65 b 90) (+ b 32) b) lit0)
           (= b lit0))))
    (t
     (literal-at-sap in-sap at lit case-fold))))

(defun %eol-match-start (in-sap line-start line-end lit lit-len lit0 case-fold
                         has-prefix cs-lo cs-hi min-prefix)
  "Where the match of an EOL suffix starts in the line from LINE-START to
LINE-END of the memory at IN-SAP, or -1 if it does not match.  It is the
literal LIT at the end of the line, after at least MIN-PREFIX bytes of the
character set CS-LO and CS-HI, which HAS-PREFIX says are there."
  (declare (type sb-sys:system-area-pointer in-sap)
           (type fixnum line-start line-end lit-len min-prefix)
           (type ub8-vector lit)
           (type (unsigned-byte 8) lit0)
           (type (unsigned-byte 64) cs-lo cs-hi))
  (let ((lit-start (- line-end lit-len)))
    (declare (type fixnum lit-start))
    (if (and (>= lit-start line-start)
             (%eol-lit-match-p in-sap lit-start lit lit-len lit0 case-fold))
        (let ((m-start lit-start))
          (declare (type fixnum m-start))
          (when has-prefix
            (loop while (and (> m-start line-start)
                             (%eol-in-cs-p (sb-sys:sap-ref-8 in-sap
                                                             (1- m-start))
                                           cs-lo cs-hi))
                  do (decf m-start)))
          (if (>= (- lit-start m-start) min-prefix)
              m-start
              -1))
        -1)))

(defun %eol-replace (slab in-sap rep-ops rep-bytes registers dynamic-rep-p utf8
                     m-start m-end)
  "Add the replacement for the match from M-START to M-END of the memory at
IN-SAP to SLAB.  It is the operations REP-OPS, with REGISTERS holding the
match, if DYNAMIC-REP-P, and the bytes REP-BYTES if not."
  (declare (type out-slab slab)
           (type sb-sys:system-area-pointer in-sap)
           (type simple-vector rep-ops)
           (type ub8-vector rep-bytes)
           (type fixnum-vector registers)
           (type fixnum m-start m-end))
  (if dynamic-rep-p
      (progn
        (setf (aref registers 0) m-start
              (aref registers 1) m-end)
        (emit-replacement slab in-sap rep-ops registers utf8))
      (slab-append-u8 slab rep-bytes)))

(defmacro %define-sed-subst-eol-suffix-tiers ()
  `(progn
     ,@(loop for tier in (compiled-tiers)
             for fn-name = (%tier-fn-name 'sed-subst-eol-suffix-chunk tier)
             collect
             `(defun ,fn-name (spec es in-sap chunk-start chunk-end slab registers)
                (declare (type subst-spec spec)
                         (type eol-suffix es)
                         (type sb-sys:system-area-pointer in-sap)
                         (type fixnum chunk-start chunk-end)
                         (type out-slab slab)
                         (type fixnum-vector registers)
                         (optimize (speed 3) (safety 0) (debug 0)))
                (when (>= chunk-start chunk-end)
                  (return-from ,fn-name nil))
                (let* ((lit (es-lit es))
                       (lit-len (length lit))
                       (lit0 (if (plusp lit-len) (aref lit 0) 0))
                       (case-fold (es-case-fold es))
                       (has-prefix (es-has-prefix es))
                       (cs-lo (es-cs-lo es))
                       (cs-hi (es-cs-hi es))
                       (min-prefix (es-min-prefix es))
                       (delim (es-delim es))
                       (quiet-p (sspec-quiet-p spec))
                       (dynamic-rep-p (sspec-dynamic-rep-p spec))
                       (utf8 (and (sspec-regexp spec) (re-utf8 (sspec-regexp spec))))
                       (rep-bytes (sspec-rep-bytes spec))
                       (rep-ops (sspec-rep-ops spec))
                       (cursor chunk-start)
                       (line-start chunk-start)
                       (i chunk-start))
                  (declare (type ub8-vector lit rep-bytes)
                           (type fixnum lit-len min-prefix cursor line-start i)
                           (type (unsigned-byte 8) lit0 delim)
                           (type (unsigned-byte 64) cs-lo cs-hi)
                           (type simple-vector rep-ops))
                  (macrolet ((handle-line (line-end has-delim-p)
                               `(let ((m-start (%eol-match-start in-sap line-start ,line-end
                                                                 lit lit-len lit0 case-fold
                                                                 has-prefix cs-lo cs-hi
                                                                 min-prefix)))
                                  (declare (type fixnum m-start))
                                  (when (>= m-start 0)
                                    (slab-append-sap slab in-sap
                                                     (if quiet-p line-start cursor) m-start)
                                    (%eol-replace slab in-sap rep-ops rep-bytes registers
                                                  dynamic-rep-p utf8 m-start ,line-end)
                                    (cond (quiet-p
                                           ,(when has-delim-p
                                              `(slab-append-byte slab delim)))
                                          (t
                                           (setf cursor ,line-end)))))))
                    (do-delimiters/tier ,tier (nl in-sap i chunk-end delim)
                      (handle-line nl t)
                      (setf line-start (1+ nl)))
                    (when (< line-start chunk-end)
                      (handle-line chunk-end nil))
                    (unless quiet-p
                      (if (= cursor chunk-start)
                          (slab-set-passthrough slab in-sap chunk-start chunk-end)
                          (slab-append-sap slab in-sap cursor chunk-end)))))))))

(%define-sed-subst-eol-suffix-tiers)

(define-tiered-dispatch sed-subst-eol-suffix-chunk
    (spec es in-sap chunk-start chunk-end slab registers)
  :doc "Substitute in the lines from CHUNK-START to CHUNK-END of the memory at IN-SAP
for a SPEC whose pattern is an EOL suffix ES, [cs]*<lit>$ or <lit>$, looking
for the line ends a vector/word at a time.  Write to SLAB, with REGISTERS to hold
the match for the replacement."
  :declarations ((declare (type subst-spec spec)
                          (type eol-suffix es)
                          (type sb-sys:system-area-pointer in-sap)
                          (type fixnum chunk-start chunk-end)
                          (type out-slab slab)
                          (type fixnum-vector registers))))

(defmacro %chunk-emit-rep (m-start m-end dynamic-rep-p)
  "Write the replacement for the match M-START..M-END to the slab.  If
DYNAMIC-REP-P, which is known where the macro is expanded, REP-OPS makes it
out of the REGISTERS, and otherwise it is REP-BYTES."
  (if dynamic-rep-p
      `(progn
         (setf (aref registers 0) ,m-start
               (aref registers 1) ,m-end)
         (emit-replacement slab in-sap rep-ops registers utf8))
      `(slab-append-u8 slab rep-bytes)))

(defmacro %chunk-find-lit (from limit)
  "Find the literal of the substitution in the memory from FROM, and before
LIMIT.  Return where it starts, or a negative number."
  `(%find-literal-sap in-sap ,from ,limit literal pat-len rare-a rare-b case-fold))

(defmacro %chunk-flush-tail ()
  "Add what the chunk has left after CURSOR to the slab, or hand the chunk on
untouched if nothing was replaced."
  `(if (= cursor chunk-start)
       (slab-set-passthrough slab in-sap chunk-start chunk-end)
       (slab-append-sap slab in-sap cursor chunk-end)))

(defmacro %lit-hit-global (dynamic-rep-p)
  "Replace the literal that the global substitution found at HIT, and go on
after it, without looking at lines."
  `(let ((after (+ hit pat-len)))
     (declare (type fixnum after))
     (slab-append-sap slab in-sap cursor hit)
     (%chunk-emit-rep hit after ,dynamic-rep-p)
     (setf cursor after
           pos after)))

(defmacro %lit-hit-first (dynamic-rep-p)
  "Replace the literal that the substitution found at HIT, and go on at the
next line."
  `(let* ((after (+ hit pat-len))
          (nl (simd-find-u8-sap-forward in-sap after chunk-end delim)))
     (declare (type fixnum after nl))
     (slab-append-sap slab in-sap cursor hit)
     (%chunk-emit-rep hit after ,dynamic-rep-p)
     (setf cursor after)
     (if (< nl 0)
         (progn
           (slab-append-sap slab in-sap cursor chunk-end)
           (return))
         (setf pos (1+ nl)))))

(defmacro %lit-hit-quiet (global-p dynamic-rep-p)
  "Replace the literal that the quiet substitution found at HIT, with every
other one in the line if GLOBAL-P, and add only the lines that have a match to
the slab."
  `(let* ((after (+ hit pat-len))
          (prev-nl (simd-find-u8-sap-backward in-sap chunk-start hit delim))
          (line-start (if (< prev-nl 0) chunk-start (1+ prev-nl)))
          (nl (simd-find-u8-sap-forward in-sap after chunk-end delim))
          (line-content-end (if (< nl 0) chunk-end nl))
          (line-end (if (< nl 0) chunk-end (1+ nl))))
     (declare (type fixnum after prev-nl line-start nl line-content-end
                    line-end)
              (ignorable line-content-end))
     (slab-append-sap slab in-sap line-start hit)
     (%chunk-emit-rep hit after ,dynamic-rep-p)
     (setf cursor after)
     ,@(when global-p
         `((let ((line-limit (if (= pat-len 1)
                                 line-content-end
                                 (- (+ line-content-end 1) pat-len))))
             (declare (type fixnum line-limit))
             (loop while (< cursor line-limit)
                   for next-hit of-type fixnum
                     = (%chunk-find-lit cursor line-limit)
                   while (>= next-hit 0)
                   do (let ((next-after (+ next-hit pat-len)))
                        (declare (type fixnum next-after))
                        (slab-append-sap slab in-sap cursor next-hit)
                        (%chunk-emit-rep next-hit next-after ,dynamic-rep-p)
                        (setf cursor next-after))))))
     (slab-append-sap slab in-sap cursor line-end)
     (setf pos line-end)))

(defmacro %chunk-literal-loop (global-p quiet-p dynamic-rep-p)
  "The substitution of a literal over the chunk, for the flags that are known
where the macro is expanded: GLOBAL-P, QUIET-P and DYNAMIC-REP-P."
  `(let ((pos chunk-start)
         (cursor chunk-start)
         (lit-limit (if (= pat-len 1)
                        chunk-end
                        (- (+ chunk-end 1) pat-len))))
     (declare (type fixnum pos cursor lit-limit)
              (ignorable cursor))
     (loop
       (let ((hit (if (< pos lit-limit) (%chunk-find-lit pos lit-limit) -1)))
         (declare (type fixnum hit))
         (when (< hit 0)
           ,@(unless quiet-p
               `((%chunk-flush-tail)))
           (return))
         ,(cond
            ((and global-p (not quiet-p))
             `(%lit-hit-global ,dynamic-rep-p))
            ((and (not global-p) (not quiet-p))
             `(%lit-hit-first ,dynamic-rep-p))
            (t
             `(%lit-hit-quiet ,global-p ,dynamic-rep-p)))))))

(defmacro %rx-finish (quiet-p)
  "At the end of the chunk, add the line that had a match to the slab if the
substitution is QUIET-P, and otherwise what is left of the chunk."
  (if quiet-p
      `(when line-hit-p
         (slab-append-sap slab in-sap cursor line-end)
         (setf line-hit-p nil))
      `(%chunk-flush-tail)))

(defmacro %rx-frame-line (quiet-p)
  "Find the line around the candidate CAND when it is in a new line, and close
the line before if the substitution is QUIET-P."
  `(when (or (< line-end 0)
             (and (>= cand line-end) (< line-end chunk-end)))
     ,@(when quiet-p
         `((when line-hit-p
             (slab-append-sap slab in-sap cursor line-end)
             (setf line-hit-p nil))))
     (if (< line-end 0)
         (let* ((prev-nl (simd-find-u8-sap-backward
                          in-sap chunk-start cand delim))
                (nl (simd-find-u8-sap-forward in-sap cand chunk-end delim)))
           (declare (type fixnum prev-nl nl))
           (setf line-start (if (< prev-nl 0) chunk-start (1+ prev-nl))
                 line-content-end (if (< nl 0) chunk-end nl)
                 line-end (if (< nl 0) chunk-end (1+ nl))
                 min-next-pos -1))
         (let* ((next-nl (simd-find-u8-sap-forward
                          in-sap line-end chunk-end delim))
                (next-cend (if (< next-nl 0) chunk-end next-nl)))
           (declare (type fixnum next-nl next-cend))
           (if (<= cand next-cend)
               (setf line-start line-end
                     line-content-end next-cend
                     line-end (if (< next-nl 0) chunk-end (1+ next-nl))
                     min-next-pos -1)
               (let* ((prev-nl (simd-find-u8-sap-backward
                                in-sap (1+ next-nl) cand delim))
                      (nl (simd-find-u8-sap-forward
                           in-sap cand chunk-end delim)))
                 (declare (type fixnum prev-nl nl))
                 (setf line-start (if (< prev-nl 0)
                                      (1+ next-nl)
                                      (1+ prev-nl))
                       line-content-end (if (< nl 0) chunk-end nl)
                       line-end (if (< nl 0) chunk-end (1+ nl))
                       min-next-pos -1)))))))

(defmacro %rx-skip-candidate (quiet-p)
  "Go on after a candidate that does not match: from where the match said to,
at the next line, or leave the loop at the end of the chunk."
  `(let ((next-try (if (<= m-end -3)
                       (- -2 m-end)
                       (%next-start nil in-sap utf8 cand line-content-end))))
     (declare (type fixnum next-try))
     (if (<= next-try line-content-end)
         (setf pos next-try)
         (if (< line-end chunk-end)
             (setf pos line-end)
             (progn
               (%rx-finish ,quiet-p)
               (return))))))

(defmacro %rx-after-global-match (quiet-p)
  "Go on after the match that ended at M-END in a global substitution: past
the character that an empty match is in front of, and otherwise at M-END."
  `(if (= m-end cand)
       (if (< m-end line-content-end)
           (let ((next-p (if (and utf8
                                  (>= (sb-sys:sap-ref-8 in-sap m-end) 128))
                             (nth-value 1 (utf8-decode-sap
                                           in-sap m-end line-content-end))
                             (1+ m-end))))
             (declare (type fixnum next-p))
             (slab-append-sap slab in-sap m-end next-p)
             (setf cursor next-p
                   pos next-p))
           (if (< line-end chunk-end)
               (setf pos line-end)
               (progn
                 (%rx-finish ,quiet-p)
                 (return))))
       (setf min-next-pos m-end
             pos m-end)))

(defmacro %rx-after-first-match (quiet-p)
  "Go on at the next line after the match of a substitution that does only
the first match in a line."
  `(progn
     ,@(when quiet-p
         `((slab-append-sap slab in-sap cursor line-end)
           (setf line-hit-p nil)))
     (if (< line-end chunk-end)
         (setf pos line-end)
         (progn
           ,(unless quiet-p
              `(%chunk-flush-tail))
           (return)))))

(defmacro %rx-replace-match (global-p quiet-p dynamic-rep-p)
  "Replace the match CAND..M-END, and go on after it."
  `(progn
     ,@(when quiet-p
         `((unless line-hit-p
             (setf cursor line-start
                   line-hit-p t))))
     (slab-append-sap slab in-sap cursor cand)
     (%chunk-emit-rep cand m-end ,dynamic-rep-p)
     (setf cursor m-end)
     ,(if global-p
          `(%rx-after-global-match ,quiet-p)
          `(%rx-after-first-match ,quiet-p))))

(defmacro %chunk-regex-loop (global-p quiet-p dynamic-rep-p)
  "The substitution of a regexp over the chunk, which finds a candidate with
SIMD, finds its line, and matches the line, for the flags that are known where
the macro is expanded: GLOBAL-P, QUIET-P and DYNAMIC-REP-P."
  `(let ((pos chunk-start)
         (cursor chunk-start)
         (chunk-limit (if (and (> chunk-end chunk-start)
                               (/= (sb-sys:sap-ref-8 in-sap (1- chunk-end))
                                   delim))
                          (1+ chunk-end)
                          chunk-end))
         (line-start -1)
         (line-content-end -1)
         (line-end -1)
         (line-hit-p nil)
         (min-next-pos -1)
         (jit-sap (and regexp (re-jit-sap regexp)))
         (jit-pf-sap (and regexp (re-jit-pf-sap regexp)))
         (jit-pf-skip (if regexp (re-jit-pf-skip regexp) 0)))
     (declare (type fixnum pos cursor chunk-limit line-start line-content-end
                    line-end min-next-pos jit-pf-skip)
              (type (or null sb-sys:system-area-pointer) jit-sap jit-pf-sap)
              (type boolean line-hit-p)
              (ignorable cursor line-hit-p min-next-pos jit-sap jit-pf-sap
                         jit-pf-skip))
     (sb-sys:with-pinned-objects (registers)
       (let ((regs-sap (sb-sys:vector-sap registers)))
         (declare (ignorable regs-sap))
         (loop while (< pos chunk-limit)
               do (let ((cand (prefilter-candidate-sap
                               regexp in-sap pos chunk-end
                               chunk-start chunk-end chunk-end)))
                    (declare (type fixnum cand))
                    (when (< cand 0)
                      (%rx-finish ,quiet-p)
                      (return))
                    (%rx-frame-line ,quiet-p)
                    (let ((m-end (if (<= cand line-content-end)
                                     (%match-cand-in-sap
                                      regexp jit-sap jit-pf-sap jit-pf-skip
                                      in-sap cand line-start line-content-end
                                      registers regs-sap)
                                     -1)))
                      (declare (type fixnum m-end))
                      (cond
                        ((or (< m-end 0)
                             (and (= m-end cand) (= cand min-next-pos)))
                         (%rx-skip-candidate ,quiet-p))
                        (t
                         (%rx-replace-match ,global-p ,quiet-p
                                            ,dynamic-rep-p)))))
               finally ,(if quiet-p
                            `(when line-hit-p
                               (slab-append-sap slab in-sap cursor line-end))
                            `(%chunk-flush-tail)))))))

(defmacro %chunk-gen-loop (global-p quiet-p regex-p dynamic-rep-p)
  "The substitution loop for the flags, which are known where the macro is
expanded."
  (if regex-p
      `(%chunk-regex-loop ,global-p ,quiet-p ,dynamic-rep-p)
      `(%chunk-literal-loop ,global-p ,quiet-p ,dynamic-rep-p)))

(defmacro %chunk-dispatch-table ()
  "Choose the loop of the 16 for the DISPATCH-MASK of the flags: 8 for global,
4 for quiet, 2 for regexp and 1 for a replacement that depends on the match."
  `(case dispatch-mask
     ,@(loop for mask from 0 to 15
             collect `(,mask (%chunk-gen-loop ,(/= 0 (logand mask 8))
                                              ,(/= 0 (logand mask 4))
                                              ,(/= 0 (logand mask 2))
                                              ,(/= 0 (logand mask 1)))))))

(declaim (inline %replace-byte-chunk))
(defun %replace-byte-chunk (in-sap chunk-start chunk-end slab from to
                            case-fold)
  "Add the chunk CHUNK-START..CHUNK-END of the memory at IN-SAP to SLAB, with
the byte TO for every byte FROM, and for the other case of FROM if CASE-FOLD."
  (declare (type sb-sys:system-area-pointer in-sap)
           (type fixnum chunk-start chunk-end)
           (type out-slab slab)
           (type (unsigned-byte 8) from to)
           (optimize (speed 3) (safety 0))
           ;; The SAPs are boxed at the full call to the SIMD kernel.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((len (- chunk-end chunk-start)))
    (declare (type fixnum len))
    (when (plusp len)
      (let ((old-len (slab-len slab)))
        (declare (type fixnum old-len))
        (slab-ensure slab len)
        (sb-sys:with-pinned-objects ((slab-buf slab))
          (simd-replace-u8-sap in-sap chunk-start chunk-end
                               (sb-sys:vector-sap (slab-buf slab)) old-len
                               from to case-fold))
        (incf (slab-len slab) len)))))

(defun %whole-line-case-utf8-chunk (in-sap chunk-start chunk-end slab wcase delim)
  "Apply whole-line case conversion WCASE (:UPPER or :LOWER) over
IN-SAP[CHUNK-START..CHUNK-END) in UTF-8 mode, using SIMD transliteration on
all pure-ASCII stretches and exact per-line UTF-8 decoding only where bytes
>= 128 appear."
  (declare (type sb-sys:system-area-pointer in-sap)
           (type fixnum chunk-start chunk-end)
           (type keyword wcase)
           (type (unsigned-byte 8) delim)
           (type out-slab slab)
           (optimize (speed 3) (safety 0))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((pos chunk-start)
        (lo (if (eq wcase :upper) 97 65))
        (delta (if (eq wcase :upper) 224 32)))
    (declare (type fixnum pos)
             (type (unsigned-byte 8) lo delta))
    (flet ((translit-ascii (from to)
             (declare (type fixnum from to))
             (let ((span (- to from)))
               (declare (type fixnum span))
               (when (plusp span)
                 (let ((old-len (slab-len slab)))
                   (declare (type fixnum old-len))
                   (slab-ensure slab span)
                   (let ((buf (slab-buf slab)))
                     (declare (type ub8-vector buf))
                     (sb-sys:with-pinned-objects (buf)
                       (simd-translit-range-sap
                        in-sap (sb-sys:sap+ (sb-sys:vector-sap buf) old-len)
                        from to lo 25 delta)))
                   (setf (slab-len slab) (+ old-len span)))))))
      (declare (inline translit-ascii))
      (loop while (< pos chunk-end)
            do (let ((hi (%find-nonascii-sap in-sap pos chunk-end)))
                 (declare (type fixnum hi))
                 (when (= hi chunk-end)
                   (translit-ascii pos chunk-end)
                   (return))
                 (let* ((prev-nl (if (> hi pos)
                                     (simd-find-u8-sap-backward in-sap pos hi delim)
                                     -1))
                        (line-start (if (>= prev-nl 0) (1+ prev-nl) pos))
                        (nl (simd-find-u8-sap-forward in-sap hi chunk-end delim))
                        (line-end (if (>= nl 0) nl chunk-end)))
                   (declare (type fixnum prev-nl line-start nl line-end))
                   (translit-ascii pos line-start)
                   (let ((ve (utf8-valid-end in-sap line-start line-end)))
                     (declare (type fixnum ve))
                     (when (> ve line-start)
                       (%append-cased-sap slab in-sap line-start ve wcase :none t))
                     (when (< ve line-end)
                       (slab-append-sap slab in-sap ve line-end)))
                   (cond
                     ((>= nl 0)
                      (slab-append-byte slab delim)
                      (setf pos (1+ nl)))
                     (t
                      (return)))))))))

(defun sed-subst-chunk (spec in-sap chunk-start chunk-end slab registers)
  "Substitute for what SPEC finds in the chunk CHUNK-START..CHUNK-END of the
memory at IN-SAP, and add the result to SLAB.  The chunk begins and ends at
the line delimiter.  REGISTERS holds the match for a replacement that has to
look at it."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer in-sap)
           (type fixnum chunk-start chunk-end)
           (type out-slab slab)
           (type fixnum-vector registers)
           (optimize (speed 3) (safety 0))
           ;; The SAP is boxed at the full call to the SIMD kernel.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (>= chunk-start chunk-end)
    (return-from sed-subst-chunk nil))
  (let ((wcase (sspec-whole-line-case spec)))
    (when wcase
      (if (and (sspec-regexp spec) (re-utf8 (sspec-regexp spec)))
          (%whole-line-case-utf8-chunk in-sap chunk-start chunk-end slab wcase
                                       (sspec-line-delim spec))
          (let ((len (- chunk-end chunk-start))
                (old-len (slab-len slab)))
            (declare (type fixnum len old-len))
            (slab-ensure slab len)
            (let ((buf (slab-buf slab)))
              (declare (type ub8-vector buf))
              (sb-sys:with-pinned-objects (buf)
                (simd-translit-range-sap in-sap
                                         (sb-sys:sap+ (sb-sys:vector-sap buf) old-len)
                                         chunk-start chunk-end
                                         (if (eq wcase :upper) 97 65)
                                         25
                                         (if (eq wcase :upper) 224 32))))
            (setf (slab-len slab) (+ old-len len))))
      (return-from sed-subst-chunk nil)))
  (let ((cr (sspec-charset-run spec)))
    (when cr
      (cond
        ((null (cr-utf8-syntax cr))
         (sed-subst-charset-run-chunk spec cr in-sap chunk-start chunk-end slab
                                      registers)
         (return-from sed-subst-chunk nil))
        ((and (sspec-global-p spec) (not (sspec-quiet-p spec)))
         (sed-subst-utf8-syntax-chunk spec cr in-sap chunk-start chunk-end slab
                                      registers)
         (return-from sed-subst-chunk nil)))))
  (let ((es (sspec-eol-suffix spec)))
    (when es
      (sed-subst-eol-suffix-chunk spec es in-sap chunk-start chunk-end slab
                                  registers)
      (return-from sed-subst-chunk nil)))
  (let ((regexp (sspec-regexp spec))
        (literal (sspec-literal spec))
        (pat-len (length (sspec-literal spec)))
        (rare-a (sspec-rare-a spec))
        (rare-b (sspec-rare-b spec))
        (case-fold (sspec-case-fold spec))
        (rep-bytes (sspec-rep-bytes spec))
        (rep-ops (sspec-rep-ops spec))
        (delim (sspec-line-delim spec))
        (utf8 (and (sspec-regexp spec) (re-utf8 (sspec-regexp spec))))
        (dispatch-mask (+ (if (sspec-global-p spec) 8 0)
                          (if (sspec-quiet-p spec) 4 0)
                          (if (sspec-regex-p spec) 2 0)
                          (if (sspec-dynamic-rep-p spec) 1 0))))
    (declare (type ub8-vector literal rep-bytes)
             (type fixnum pat-len rare-a rare-b)
             (type (unsigned-byte 8) delim)
             (type (mod 16) dispatch-mask)
             (ignorable regexp literal pat-len rare-a rare-b case-fold
                        rep-bytes rep-ops delim utf8))
    (when (and (= dispatch-mask 8)
               (= pat-len 1)
               (= (length rep-bytes) 1))
      (%replace-byte-chunk in-sap chunk-start chunk-end slab
                           (aref literal 0) (aref rep-bytes 0) case-fold)
      (return-from sed-subst-chunk nil))
    (%chunk-dispatch-table)))
;;; Refinement 1: zero-allocation check-only pre-pass for -i in-place edits

(declaim (inline %eol-line-matches-p))
(defun %eol-line-matches-p (in-sap line-start line-end lit lit-len lit0
                            case-fold has-prefix cs-lo cs-hi min-prefix)
  "True if an EOL suffix matches the line from LINE-START to LINE-END of the
memory at IN-SAP.  The arguments after the line are those of %EOL-MATCH-START.
Unlike it, this wants exactly the MIN-PREFIX bytes before the literal in the
character set."
  (declare (type sb-sys:system-area-pointer in-sap)
           (type fixnum line-start line-end lit-len min-prefix)
           (type ub8-vector lit)
           (type (unsigned-byte 8) lit0)
           (type (unsigned-byte 64) cs-lo cs-hi))
  (let ((lit-start (- line-end lit-len)))
    (declare (type fixnum lit-start))
    (and (>= lit-start line-start)
         (%eol-lit-match-p in-sap lit-start lit lit-len lit0 case-fold)
         (or (not has-prefix)
             (zerop min-prefix)
             (let ((req-start (- lit-start min-prefix)))
               (declare (type fixnum req-start))
               (and (>= req-start line-start)
                    (loop for p of-type fixnum from req-start below lit-start
                          always (%eol-in-cs-p (sb-sys:sap-ref-8 in-sap p)
                                               cs-lo cs-hi))))))))

(defmacro %define-sed-check-eol-suffix-tiers ()
  `(progn
     ,@(loop for tier in (compiled-tiers)
             for fn-name = (%tier-fn-name 'sed-check-eol-suffix-chunk tier)
             collect
             `(defun ,fn-name (es in-sap chunk-start chunk-end)
                (declare (type eol-suffix es)
                         (type sb-sys:system-area-pointer in-sap)
                         (type fixnum chunk-start chunk-end)
                         (optimize (speed 3) (safety 0) (debug 0)))
                (when (>= chunk-start chunk-end)
                  (return-from ,fn-name nil))
                (let* ((lit (es-lit es))
                       (lit-len (length lit))
                       (lit0 (if (plusp lit-len) (aref lit 0) 0))
                       (case-fold (es-case-fold es))
                       (has-prefix (es-has-prefix es))
                       (cs-lo (es-cs-lo es))
                       (cs-hi (es-cs-hi es))
                       (min-prefix (es-min-prefix es))
                       (delim (es-delim es))
                       (line-start chunk-start)
                       (i chunk-start))
                  (declare (type ub8-vector lit)
                           (type fixnum lit-len min-prefix line-start i)
                           (type (unsigned-byte 8) lit0 delim)
                           (type (unsigned-byte 64) cs-lo cs-hi))
                  (when (and (zerop lit-len) (or (not has-prefix) (zerop min-prefix)))
                    (return-from ,fn-name t))
                  (flet ((check-line (line-end)
                           (declare (type fixnum line-end))
                           (when (%eol-line-matches-p in-sap line-start line-end lit lit-len
                                                      lit0 case-fold has-prefix cs-lo cs-hi
                                                      min-prefix)
                             (return-from ,fn-name t))))
                    (declare (inline check-line))
                    (do-delimiters/tier ,tier (nl in-sap i chunk-end delim)
                      (check-line nl)
                      (setf line-start (1+ nl)))
                    (when (< line-start chunk-end)
                      (check-line chunk-end))
                    nil))))))

(%define-sed-check-eol-suffix-tiers)

(define-tiered-dispatch sed-check-eol-suffix-chunk (es in-sap chunk-start chunk-end)
  :doc "True if the EOL suffix ES matches a line in the lines from CHUNK-START to
CHUNK-END of the memory at IN-SAP."
  :declarations ((declare (type eol-suffix es)
                          (type sb-sys:system-area-pointer in-sap)
                          (type fixnum chunk-start chunk-end))))

(defun %check-literal (spec in-sap chunk-start chunk-end)
  "True if the literal pattern of SPEC is in the memory at IN-SAP from
CHUNK-START to CHUNK-END."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer in-sap)
           (type fixnum chunk-start chunk-end)
           (optimize (speed 3) (safety 0)))
  (let* ((literal (sspec-literal spec))
         (pat-len (length literal))
         (limit (if (= pat-len 1)
                    chunk-end
                    (- (+ chunk-end 1) pat-len))))
    (declare (type ub8-vector literal)
             (type fixnum pat-len limit))
    (when (< chunk-start limit)
      (>= (%find-literal-sap in-sap chunk-start limit literal pat-len
                             (sspec-rare-a spec) (sspec-rare-b spec)
                             (sspec-case-fold spec))
          0))))

(defun %check-regexp (spec in-sap chunk-start chunk-end registers)
  "True if the regexp of SPEC matches in the memory at IN-SAP from CHUNK-START
to CHUNK-END.  REGISTERS holds the match."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer in-sap)
           (type fixnum chunk-start chunk-end)
           (type fixnum-vector registers)
           (optimize (speed 3) (safety 0)))
  (let ((regexp (sspec-regexp spec))
        (delim (sspec-line-delim spec))
        (chunk-limit (if (and (> chunk-end chunk-start)
                              (/= (sb-sys:sap-ref-8 in-sap (1- chunk-end))
                                  (sspec-line-delim spec)))
                         (1+ chunk-end)
                         chunk-end))
        (pos chunk-start)
        (line-start -1)
        (line-content-end -1)
        (line-end -1)
        (jit-sap (and (sspec-regexp spec) (re-jit-sap (sspec-regexp spec))))
        (jit-pf-sap (and (sspec-regexp spec)
                         (re-jit-pf-sap (sspec-regexp spec))))
        (jit-pf-skip (if (sspec-regexp spec)
                         (re-jit-pf-skip (sspec-regexp spec))
                         0)))
    (declare (type (unsigned-byte 8) delim)
             (type fixnum chunk-limit pos line-start line-content-end line-end
                   jit-pf-skip)
             (type (or null sb-sys:system-area-pointer) jit-sap jit-pf-sap)
             (ignorable jit-sap jit-pf-sap jit-pf-skip))
    (sb-sys:with-pinned-objects (registers)
      (loop with regs-sap = (sb-sys:vector-sap registers)
            while (< pos chunk-limit)
            for cand of-type fixnum = (prefilter-candidate-sap
                                       regexp in-sap pos chunk-end
                                       chunk-start chunk-end chunk-end)
            do (when (< cand 0)
                 (return nil))
               (when (or (< line-end 0)
                         (and (>= cand line-end) (< line-end chunk-end)))
                 (let ((prev-nl (simd-find-u8-sap-backward in-sap chunk-start
                                                           cand delim))
                       (nl (simd-find-u8-sap-forward in-sap cand chunk-end
                                                     delim)))
                   (declare (type fixnum prev-nl nl))
                   (setf line-start (if (< prev-nl 0) chunk-start (1+ prev-nl))
                         line-content-end (if (< nl 0) chunk-end nl)
                         line-end (if (< nl 0) chunk-end (1+ nl)))))
               (let ((m (if (<= cand line-content-end)
                            (%match-cand-in-sap regexp jit-sap jit-pf-sap
                                                jit-pf-skip in-sap cand
                                                line-start line-content-end
                                                registers regs-sap)
                            -1)))
                 (declare (type fixnum m))
                 (when (>= m 0)
                   (return t))
                 (let ((next-try (if (<= m -3)
                                     (- -2 m)
                                     (%next-start nil in-sap (re-utf8 regexp)
                                                  cand line-content-end))))
                   (declare (type fixnum next-try))
                   (if (<= next-try line-content-end)
                       (setf pos next-try)
                       (if (< line-end chunk-end)
                           (setf pos line-end)
                           (return nil)))))
            finally (return nil)))))

(defun sed-subst-check-chunk (spec in-sap chunk-start chunk-end registers)
  "True if SPEC matches anywhere in the lines from CHUNK-START to CHUNK-END
of the memory at IN-SAP.  REGISTERS holds the match.  Nothing is written."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer in-sap)
           (type fixnum chunk-start chunk-end)
           (type fixnum-vector registers)
           (optimize (speed 3) (safety 0)))
  (cond
    ((>= chunk-start chunk-end)
     nil)
    ((not (sspec-regex-p spec))
     (%check-literal spec in-sap chunk-start chunk-end))
    ((and (sspec-charset-run spec)
          (null (cr-utf8-syntax (sspec-charset-run spec))))
     (>= (simd-find-charset-run-start-sap in-sap chunk-start chunk-end
                                          (sspec-charset-run spec))
         0))
    ((sspec-eol-suffix spec)
     (sed-check-eol-suffix-chunk (sspec-eol-suffix spec) in-sap chunk-start
                                 chunk-end))
    (t
     (%check-regexp spec in-sap chunk-start chunk-end registers))))

;;; Refinement 2: equal-length direct in-place patch loop

(defun sed-patch-in-place-p (spec)
  "True when SPEC can overwrite matched bytes directly in a writable mmap."
  (and (not (sspec-regex-p spec))
       (not (sspec-quiet-p spec))
       (not (sspec-dynamic-rep-p spec))
       (= (length (sspec-literal spec))
          (length (sspec-rep-bytes spec)))))

(defun sed-patch-in-place-chunk (spec sap chunk-start chunk-end)
  "Patch equal-length literal matches directly inside writable SAP[CHUNK-START..CHUNK-END).
Returns the number of replacements applied (or the chunk byte length when
single-byte global replacement takes the SIMD fast path)."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer sap)
           (type fixnum chunk-start chunk-end)
           (optimize (speed 3) (safety 0)))
  (let* ((literal (sspec-literal spec))
         (rep-bytes (sspec-rep-bytes spec))
         (pat-len (length literal))
         (rare-a (sspec-rare-a spec))
         (rare-b (sspec-rare-b spec))
         (case-fold (sspec-case-fold spec))
         (global-p (sspec-global-p spec))
         (delim (sspec-line-delim spec))
         (pos chunk-start)
         (lit-limit (if (= pat-len 1) chunk-end (- (+ chunk-end 1) pat-len)))
         (count 0))
    (declare (type ub8-vector literal rep-bytes)
             (type fixnum pat-len rare-a rare-b pos lit-limit count)
             (type (unsigned-byte 8) delim))
    (when (and global-p (= pat-len 1))
      (simd-replace-u8-sap sap chunk-start chunk-end sap chunk-start
                           (aref literal 0) (aref rep-bytes 0) case-fold)
      (return-from sed-patch-in-place-chunk
        (the fixnum (- chunk-end chunk-start))))
    (loop while (< pos lit-limit)
          for hit of-type fixnum = (%find-literal-sap sap pos lit-limit literal pat-len
                                                      rare-a rare-b case-fold)
          while (>= hit 0)
          do (sb-kernel:copy-ub8-to-system-area rep-bytes 0 sap hit pat-len)
             (incf count)
             (let ((after (+ hit pat-len)))
               (declare (type fixnum after))
               (if global-p
                   (setf pos after)
                   (let ((nl (simd-find-u8-sap-forward sap after chunk-end delim)))
                     (declare (type fixnum nl))
                     (if (< nl 0)
                         (return count)
                         (setf pos (1+ nl)))))))
    count))

;;; Parallel line-snapped chunking over mmap'd or contiguous SAP

(defun compute-line-chunks (sap total-end nchunks delim &key (start 0))
  "Partition SAP[START..TOTAL-END) into line-delimited (START . END) pairs."
;; For large inputs uses adaptive 1 MiB chunks stepping down to 256 KiB in the
;; final 4 MiB so trailing work steals finish without head-of-line stalls.
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start total-end nchunks)
           (type (unsigned-byte 8) delim))
  (let ((span (- total-end start)))
    (declare (type fixnum span))
    (if (< span +parallel-min-size+)
        (vector (cons start total-end))
        (loop with large-step of-type fixnum = +wave-chunk-bytes+
              with small-step of-type fixnum = (* 256 1024)
              with tail-threshold of-type fixnum = (* 4 1024 1024)
              with adaptive-p = (>= span (* 2 +parallel-min-size+))
              with even-step of-type fixnum = (max small-step (ceiling span (max 1 nchunks)))
              with ranges = nil
              with prev of-type fixnum = start
              while (< prev total-end)
              for rem of-type fixnum = (- total-end prev)
              for step of-type fixnum = (if adaptive-p
                                            (if (> rem tail-threshold)
                                                large-step
                                                small-step)
                                            even-step)
              for guess of-type fixnum = (+ prev step)
              do (if (>= guess total-end)
                     (progn
                       (push (cons prev total-end) ranges)
                       (setf prev total-end))
                     (let ((nl (simd-find-u8-sap-forward sap guess total-end delim)))
                       (declare (type fixnum nl))
                       (let ((bound (if (< nl 0) total-end (1+ nl))))
                         (push (cons prev bound) ranges)
                         (setf prev bound))))
              finally (return (coerce (nreverse ranges) 'simple-vector))))))

(declaim (inline %flush-slab %release-mmap-prefix))
(defun %flush-slab (out-fd slab)
  (declare (type fixnum out-fd)
           (type out-slab slab)
           (optimize (speed 3) (safety 0))
           ;; The SAP is boxed at the full call to FULL-WRITE.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((psap (slab-pass-sap slab)))
    (cond
      (psap
       (full-write out-fd psap (slab-pass-len slab)))
      ((plusp (slab-len slab))
       (sb-sys:with-pinned-objects ((slab-buf slab))
         (full-write out-fd (sb-sys:vector-sap (slab-buf slab))
                     (slab-len slab)))))))

(defun %release-mmap-prefix (sap released-to done-end)
  "Advise the kernel to drop completed page-aligned MAP_PRIVATE file pages
strictly before DONE-END. Returns updated RELEASED-TO."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum released-to done-end)
           ;; The SAP is boxed at the full call to %MADVISE.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((page-end (logandc2 done-end 4095)))
    (declare (type fixnum page-end))
    (if (> page-end released-to)
        (progn
          (%madvise (sb-sys:sap+ sap released-to)
                    (the fixnum (- page-end released-to))
                    +madv-dontneed+)
          page-end)
        released-to)))

(defun %flush-slabs (out-fd aux-out-fd slab)
  (declare (type fixnum out-fd)
           (type out-slab slab)
           (optimize (speed 3) (safety 0)))
  (or (%flush-slab out-fd slab)
      (when (and aux-out-fd (slab-aux slab))
        (%flush-slab (the fixnum aux-out-fd) (the out-slab (slab-aux slab))))))

(defconstant +q-next-claim+ 0)
(defconstant +q-next-write+ 1)
(defconstant +q-waiting-workers+ 2)
(defconstant +q-writer-waiting+ 3)
(defconstant +q-abort+ 4)

(defun %ring-notify-abort (state lock chunk-ready-wq slot-free-wq code)
  (declare (type simple-vector state) (type fixnum code))
  (setf (svref state +q-abort+) code)
  (sb-thread:barrier (:memory))
  (sb-thread:with-mutex (lock)
    (sb-thread:condition-notify chunk-ready-wq)
    (sb-thread:condition-broadcast slot-free-wq)))

(defun %ring-wait-chunk (state slot-ready lock chunk-ready-wq idx slot)
  (declare (type simple-vector state)
           (type fixnum-vector slot-ready)
           (type fixnum idx slot))
  (when (/= (the fixnum (svref state +q-abort+)) 0)
    (return-from %ring-wait-chunk nil))
  (unless (= (aref slot-ready slot) idx)
    (sb-thread:with-mutex (lock)
      (setf (svref state +q-writer-waiting+) t)
      (unwind-protect
           (loop
             (sb-thread:barrier (:memory))
             (when (/= (the fixnum (svref state +q-abort+)) 0)
               (return-from %ring-wait-chunk nil))
             (when (= (aref slot-ready slot) idx)
               (return))
             (sb-thread:condition-wait chunk-ready-wq lock))
        (setf (svref state +q-writer-waiting+) nil))))
  (sb-thread:barrier (:read))
  t)

(defun %ring-claim-chunk (state lock slot-free-wq nchunks ring-size)
  (declare (type simple-vector state)
           (type fixnum nchunks ring-size))
  (loop
    (when (/= (the fixnum (svref state +q-abort+)) 0)
      (return -1))
    (let ((c (the fixnum (svref state +q-next-claim+)))
          (nw (the fixnum (svref state +q-next-write+))))
      (declare (type fixnum c nw))
      (cond
        ((>= c nchunks)
         (return -1))
        ((< c (+ nw ring-size))
         (when (= c (the fixnum (sb-ext:cas (svref state +q-next-claim+) c (1+ c))))
           (return c)))
        (t
         (sb-thread:with-mutex (lock)
           (setf (svref state +q-waiting-workers+)
                 (1+ (the fixnum (svref state +q-waiting-workers+))))
           (unwind-protect
                (progn
                  (sb-thread:barrier (:memory))
                  (let ((c2 (the fixnum (svref state +q-next-claim+)))
                        (nw2 (the fixnum (svref state +q-next-write+))))
                    (declare (type fixnum c2 nw2))
                    (when (and (zerop (the fixnum (svref state +q-abort+)))
                               (< c2 nchunks)
                               (>= c2 (+ nw2 ring-size)))
                      (sb-thread:condition-wait slot-free-wq lock))))
             (setf (svref state +q-waiting-workers+)
                   (1- (the fixnum (svref state +q-waiting-workers+)))))))))))

;;; A "wave" is one pass of CHUNK-FN over line-aligned chunks of the input.
;;; Workers claim chunks from a shared counter and fill one output slab per
;;; chunk.  The slabs form a small ring, and the calling thread writes them
;;; out in chunk order.  The counters and flags that threads share live in
;;; the vector STATE, and the single mutex only puts threads to sleep and
;;; wakes them; the fast paths use compare-and-swap and memory barriers.
(defstruct (wave-run (:conc-name wr-) (:copier nil)
                     (:constructor make-wave-run
                         (sap chunks chunk-fn out-fd aux-out-fd release-mmap-p
                          released-to slab-cap aux-cap)))
  "The state of one run of CHUNK-FN over the CHUNKS of the memory at SAP, the
slabs of which are written to OUT-FD, and to AUX-OUT-FD if it is given, in
chunk order.  The memory is released as it is written if RELEASE-MMAP-P, up to
RELEASED-TO.  SLAB-CAP and AUX-CAP are the sizes of the slabs.  The other
slots belong to the ring of slabs that the workers fill: its size, the slabs,
the chunk that each slot holds, the shared STATE of the queue with its LOCK and
two wait queues, the write errno and what has been done with the workers."
  (sap nil :type sb-sys:system-area-pointer)
  (chunks #() :type simple-vector)
  (chunk-fn nil :type function)
  (out-fd 0 :type fixnum)
  (aux-out-fd nil)
  (release-mmap-p nil)
  (released-to 0 :type fixnum)
  (slab-cap 0 :type fixnum)
  (aux-cap 0 :type fixnum)
  (ring-size 0 :type fixnum)
  (slabs #() :type simple-vector)
  (slot-ready (make-array 0 :element-type 'fixnum) :type fixnum-vector)
  ;; [0]=next-claim [1]=next-write [2]=waiting-workers
  ;; [3]=writer-waiting [4]=abort (0=ok, 1=write-err, 2=worker-err)
  (state (vector 0 0 0 nil 0) :type simple-vector)
  (lock (sb-thread:make-mutex :name "sed-ring-queue"))
  (slot-free-wq (sb-thread:make-waitqueue :name "sed-slot-free"))
  (chunk-ready-wq (sb-thread:make-waitqueue :name "sed-chunk-ready"))
  (dispatched-p nil)
  (drained-p nil)
  (write-err nil))

(defun %wr-aux-slab (wr)
  "Make the slab of the wave run WR that takes the second output, if any."
  (declare (type wave-run wr))
  (when (wr-aux-out-fd wr)
    (make-out-slab :init-cap (wr-aux-cap wr) :allow-pass nil)))

(defun %wr-new-slab (wr)
  "Make a slab for the wave run WR."
  (declare (type wave-run wr))
  (make-out-slab :init-cap (wr-slab-cap wr)
                 :allow-pass t
                 :aux (%wr-aux-slab wr)))

(defun %wr-release-through (wr chunk-end)
  "Release the memory of the wave run WR that is written, up to CHUNK-END."
  (declare (type wave-run wr)
           (type fixnum chunk-end))
  (when (wr-release-mmap-p wr)
    (setf (wr-released-to wr)
          (%release-mmap-prefix (wr-sap wr) (wr-released-to wr) chunk-end))))

(defun %wr-run-serial (wr worker-init)
  "Run the wave run WR in this thread, with the state that WORKER-INIT makes.
Return a write errno, or NIL."
  (declare (type wave-run wr)
           (type function worker-init))
  (loop with slab = (%wr-new-slab wr)
        with wstate = (funcall worker-init)
        with chunks = (wr-chunks wr)
        for idx of-type fixnum from 0 below (length chunks)
        for range = (svref chunks idx)
        do (slab-reset slab)
           (funcall (wr-chunk-fn wr) (wr-sap wr) (car range) (cdr range) slab
                    wstate)
           (let ((werr (%flush-slabs (wr-out-fd wr) (wr-aux-out-fd wr) slab)))
             (when werr
               (return werr)))
           (%wr-release-through wr (cdr range))))

(defun %wr-abort (wr code)
  "Stop the workers of the wave run WR, with the abort CODE."
  (declare (type wave-run wr))
  (%ring-notify-abort (wr-state wr) (wr-lock wr) (wr-chunk-ready-wq wr)
                      (wr-slot-free-wq wr) code))

(defun %wr-wake-writer-for (wr idx)
  "Wake the writer of the wave run WR if it sleeps until the chunk IDX."
  (declare (type wave-run wr)
           (type fixnum idx))
  (let ((state (wr-state wr)))
    (when (and (svref state +q-writer-waiting+)
               (= idx (the fixnum (svref state +q-next-write+))))
      (sb-thread:with-mutex ((wr-lock wr))
        (when (svref state +q-writer-waiting+)
          (sb-thread:condition-notify (wr-chunk-ready-wq wr)))))))

(defun %wr-fill-chunk (wr idx wstate)
  "Run the chunk IDX of the wave run WR with WSTATE, into its slab of the ring."
  (declare (type wave-run wr)
           (type fixnum idx))
  (let* ((slot (rem idx (wr-ring-size wr)))
         (range (svref (wr-chunks wr) idx))
         (slab (slab-reset (svref (wr-slabs wr) slot))))
    (declare (type fixnum slot))
    (funcall (wr-chunk-fn wr) (wr-sap wr) (car range) (cdr range) slab wstate)
    (sb-thread:barrier (:write))
    (setf (aref (wr-slot-ready wr) slot) idx)
    (sb-thread:barrier (:memory))
    (%wr-wake-writer-for wr idx)))

(defun %wr-work-until-done (wr wstate)
  "Claim and run the chunks of the wave run WR with WSTATE until none is left."
  (declare (type wave-run wr))
  (loop for idx of-type fixnum = (%ring-claim-chunk
                                  (wr-state wr) (wr-lock wr)
                                  (wr-slot-free-wq wr) (length (wr-chunks wr))
                                  (wr-ring-size wr))
        while (>= idx 0)
        do (%wr-fill-chunk wr idx wstate)))

(defun %wr-worker-main (wr wstate)
  "Work for the wave run WR with WSTATE.  Abort the run if that is left
by anything but its end."
  (declare (type wave-run wr))
  (let ((completed-p nil))
    (unwind-protect
         (progn
           (%wr-work-until-done wr wstate)
           (setf completed-p t))
      (unless completed-p
        (%wr-abort wr 2)))))

(defun %wr-stop-on-write-error (wr werr)
  "Stop the wave run WR because writing failed with the errno WERR."
  (declare (type wave-run wr))
  (setf (wr-write-err wr) werr
        (svref (wr-state wr) +q-abort+) 1)
  (sb-thread:barrier (:memory))
  (sb-thread:with-mutex ((wr-lock wr))
    (sb-thread:condition-broadcast (wr-slot-free-wq wr))))

(defun %wr-free-slot (wr idx)
  "Tell the workers of the wave run WR that the chunk IDX is written."
  (declare (type wave-run wr)
           (type fixnum idx))
  (let ((state (wr-state wr)))
    (sb-thread:barrier (:memory))
    (setf (svref state +q-next-write+) (1+ idx))
    (sb-thread:barrier (:memory))
    (when (plusp (the fixnum (svref state +q-waiting-workers+)))
      (sb-thread:with-mutex ((wr-lock wr))
        (sb-thread:condition-notify (wr-slot-free-wq wr))))))

(defun %wr-write-in-order (wr)
  "Write the slabs of the wave run WR in chunk order, in the caller's thread."
  (declare (type wave-run wr))
  (loop with size of-type fixnum = (wr-ring-size wr)
        for idx of-type fixnum from 0 below (length (wr-chunks wr))
        for slot of-type fixnum = (rem idx size)
        do (unless (%ring-wait-chunk (wr-state wr) (wr-slot-ready wr)
                                     (wr-lock wr) (wr-chunk-ready-wq wr)
                                     idx slot)
             (return))
           (let ((werr (%flush-slabs (wr-out-fd wr) (wr-aux-out-fd wr)
                                     (svref (wr-slabs wr) slot))))
             (when werr
               (%wr-stop-on-write-error wr werr)
               (return)))
           (%wr-release-through wr (cdr (svref (wr-chunks wr) idx)))
           (%wr-free-slot wr idx)))

(defun %wr-init-ring (wr nworkers)
  "Make the ring of slabs of the wave run WR for NWORKERS workers."
  (declare (type wave-run wr)
           (type fixnum nworkers))
  (let ((size (min (length (wr-chunks wr)) (+ nworkers 2))))
    (declare (type fixnum size))
    (setf (wr-ring-size wr) size
          (wr-slabs wr) (make-array size)
          (wr-slot-ready wr) (make-array size :element-type 'fixnum
                                              :initial-element -1))
    (dotimes (s size)
      (setf (svref (wr-slabs wr) s) (%wr-new-slab wr)))))

(defun %wr-run-ring (wr lease nworkers worker-init)
  "Run the wave run WR on NWORKERS workers of LEASE, with the states that
WORKER-INIT makes, while the caller writes the slabs.  Return a write errno,
or NIL."
  (declare (type wave-run wr)
           (type fixnum nworkers)
           (type function worker-init))
  (%wr-init-ring wr nworkers)
  (let ((wstates (make-array nworkers)))
    (dotimes (w nworkers)
      (setf (svref wstates w) (funcall worker-init)))
    (unwind-protect
         (progn
           (dotimes (w nworkers)
             (let ((wstate (svref wstates w)))
               (dispatch-worker lease w
                                (lambda (buf-sap)
                                  (declare (ignore buf-sap))
                                  (%wr-worker-main wr wstate)))
               (setf (wr-dispatched-p wr) t)))
           (%wr-write-in-order wr)
           (let ((err (wait-lease lease)))
             (setf (wr-drained-p wr) t)
             (when err
               (error err)))
           (wr-write-err wr))
      (when (and (wr-dispatched-p wr) (not (wr-drained-p wr)))
        (%wr-abort wr 1)
        (ignore-errors (wait-lease lease))))))

(defun %run-wave-chunks (sap start total-end delim threads out-fd worker-init
                         chunk-fn
                         &key release-mmap-p bandwidth-bound-p pre-chunks
                              aux-out-fd
                              (slab-init-cap +wave-slab-init-bytes+)
                              max-workers)
  "Run CHUNK-FN over the lines of SAP[START..TOTAL-END), which end in DELIM,
on THREADS workers, or at most four if BANDWIDTH-BOUND-P, and MAX-WORKERS if
it is given.  Each worker has the state that WORKER-INIT makes, and the chunk
function gets it as its last argument.  The chunks are PRE-CHUNKS if given.
The slabs that the chunk function fills are written to OUT-FD in chunk order.
With AUX-OUT-FD, a second slab for each chunk is written to it as well.  The
memory written is released if RELEASE-MMAP-P.  Return NIL, or a write errno."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start total-end threads out-fd slab-init-cap)
           (type (unsigned-byte 8) delim)
           (type function worker-init chunk-fn))
  (when (<= total-end start)
    (return-from %run-wave-chunks nil))
  (let* ((span (- total-end start))
         (base-workers (if bandwidth-bound-p
                           (min (max 1 threads) 4)
                           (max 1 threads)))
         (workers (if max-workers
                      (min base-workers (max 1 (the fixnum max-workers)))
                      base-workers))
         (chunks (or pre-chunks
                     (compute-line-chunks sap total-end workers delim
                                          :start start)))
         (nchunks (length chunks))
         (wr (make-wave-run sap chunks chunk-fn out-fd aux-out-fd
                            release-mmap-p (logand (the fixnum (+ start 4095))
                                    (lognot 4095))
                            (min slab-init-cap (max 4096 span))
                            (min (* 512 1024) (max 4096 span)))))
    (declare (type fixnum span base-workers workers nchunks)
             (type simple-vector chunks))
    (if (or (= nchunks 1) (<= workers 1))
        (%wr-run-serial wr worker-init)
        (let ((lease (checkout-workers (min nchunks workers))))
          (unwind-protect
               (let ((k (lease-worker-count lease)))
                 (declare (type fixnum k))
                 (if (zerop k)
                     (%wr-run-serial wr worker-init)
                     (%wr-run-ring wr lease (min nchunks k) worker-init)))
            (release-workers lease))))))

(defun sed-subst-slice-parallel (spec sap start end out-fd
                                 &key (threads (min 8 (ncpus)))
                                      release-mmap-p)
  "Execute SUBST-SPEC over SAP[START..END) in wave-buffered parallel batches and
write ordered output to OUT-FD.  Returns NIL on success or an errno on write failure."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end out-fd threads)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((lit-p (and (not (sspec-regex-p spec))
                     (null (sspec-charset-run spec))))
         (cr (sspec-charset-run spec))
         (ascii-cr-p (and cr (null (cr-utf8-syntax cr))))
         (wcase-p (not (null (sspec-whole-line-case spec))))
         (simd-bw-p (and (or lit-p wcase-p)
                         (tier-shuffle-p (simd-tier)))))
    (%run-wave-chunks
     sap start end (sspec-line-delim spec) threads out-fd
     (lambda ()
       (if (sspec-regex-p spec)
           (make-regexp-registers (sspec-regexp spec))
           (make-array 2 :element-type 'fixnum :initial-element -1)))
     (lambda (s cstart cend slab regs)
       (sed-subst-chunk spec s cstart cend slab regs))
     :release-mmap-p release-mmap-p
     :bandwidth-bound-p simd-bw-p
     :slab-init-cap (if (sspec-quiet-p spec) (* 64 1024) +wave-slab-init-bytes+)
     :max-workers (cond
                    (simd-bw-p 4)
                    ((or (sspec-eol-suffix spec) ascii-cr-p lit-p wcase-p) 8)
                    (t (min threads 8))))))

(defun sed-subst-sap-parallel (spec sap len out-fd
                               &key (threads (min 8 (ncpus)))
                                    release-mmap-p)
  "Execute SUBST-SPEC over SAP[0..LEN) in wave-buffered parallel batches and
write ordered output to OUT-FD.  Returns NIL on success or an errno on write failure."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads))
  (sed-subst-slice-parallel spec sap 0 len out-fd
                            :threads threads
                            :release-mmap-p release-mmap-p))

;;; Fast filter path (/pat/d and -n '/pat/p')
(declaim (inline %line-bounds %slab-keep-rest))
(defun %line-bounds (sap lo from scan-from end delim)
  "Find the line around the offset FROM in SAP[LO..END).  Return its start,
the end of its text before the delimiter, and its end after the delimiter.
The search for the end of the line begins at SCAN-FROM, which is FROM or
after it."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum lo from scan-from end)
           (type (unsigned-byte 8) delim))
  (let* ((prev-nl (if (= from lo)
                      -1
                      (simd-find-u8-sap-backward sap lo from delim)))
         (nl (simd-find-u8-sap-forward sap scan-from end delim)))
    (declare (type fixnum prev-nl nl))
    (values (if (< prev-nl 0) lo (1+ prev-nl))
            (if (< nl 0) end nl)
            (if (< nl 0) end (1+ nl)))))

(defun %slab-keep-rest (out-slab sap start end copy-start)
  "Keep SAP[COPY-START..END) in OUT-SLAB after the lines before it were
dropped.  When nothing was dropped from START, pass the whole range through."
  (declare (type out-slab out-slab)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end copy-start))
  (if (= copy-start start)
      (slab-set-passthrough out-slab sap start end)
      (when (< copy-start end)
        (slab-append-sap out-slab sap copy-start end))))

(defun %filter-chunk-literal (regexp lit pf keep-matching-p sap start end out-slab)
  "Filter SAP[START..END) with the literal LIT, which REGEXP matches, by
searching the bytes with SIMD."
  (declare (type compiled-regexp regexp)
           (type ub8-vector lit)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type out-slab out-slab)
           (optimize (speed 3) (safety 0)))
  (let* ((delim (re-line-delim regexp))
         (pat-len (length lit))
         (case-fold (re-case-fold regexp))
         (rare-a (pf-rare-a pf))
         (rare-b (pf-rare-b pf))
         (lit-limit (if (= pat-len 1) end (- (+ end 1) pat-len)))
         (pos start))
    (declare (type fixnum pat-len rare-a rare-b lit-limit pos)
             (type (unsigned-byte 8) delim))
    (loop while (< pos lit-limit)
          for hit of-type fixnum = (%find-literal-sap sap pos lit-limit lit pat-len
                                                      rare-a rare-b case-fold)
          do (when (< hit 0)
               (return))
             (multiple-value-bind (line-start text-end rec-end)
                 (%line-bounds sap pos hit (+ hit pat-len) end delim)
               (declare (type fixnum line-start text-end rec-end)
                        (ignore text-end))
               (if keep-matching-p
                   (slab-append-sap out-slab sap line-start rec-end)
                   (when (> line-start pos)
                     (slab-append-sap out-slab sap pos line-start)))
               (setf pos rec-end)))
    (unless keep-matching-p
      (%slab-keep-rest out-slab sap start end pos))))

(declaim (inline %candidate-line-matches-p))
(defun %candidate-line-matches-p (regexp bol-pf-p jit-sap jit-pf-sap jit-pf-skip
                                  sap cand line-start cend regs regs-sap)
  "Say whether the line LINE-START..CEND of the memory at SAP, with the
candidate of the prefilter at CAND, matches REGEXP.  BOL-PF-P is true if the
prefilter looks for a match at the start of a line.  JIT-SAP, JIT-PF-SAP and
JIT-PF-SKIP are the compiled code of REGEXP and of its prefilter.  REGS and
its address REGS-SAP hold the registers."
  (declare (type compiled-regexp regexp)
           (type sb-sys:system-area-pointer sap)
           (type fixnum jit-pf-skip cand line-start cend)
           (type (or null sb-sys:system-area-pointer) jit-sap jit-pf-sap)
           (type fixnum-vector regs)
           (optimize (speed 3) (safety 0)))
  (let ((m (if (<= cand cend)
               (%match-cand-in-sap regexp jit-sap jit-pf-sap jit-pf-skip sap
                                   cand line-start cend regs regs-sap)
               -1)))
    (declare (type fixnum m))
    (cond
      ((>= m 0) t)
      (bol-pf-p nil)
      (t
       (let ((next-try (if (<= m -3)
                           (- -2 m)
                           (%next-start nil sap (re-utf8 regexp) cand cend))))
         (declare (type fixnum next-try))
         (and (<= next-try cend)
              (not (null (search-sap regexp sap next-try cend line-start cend
                                     cend regs)))))))))

(defun %filter-chunk-prefiltered (regexp pf keep-matching-p sap start end
                                  out-slab regs)
  "Filter SAP[START..END) with REGEXP, which has the prefilter PF: find a
candidate with SIMD, then match only the line of the candidate."
  (declare (type compiled-regexp regexp)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type out-slab out-slab)
           (type fixnum-vector regs)
           (optimize (speed 3) (safety 0)))
  (let ((delim (re-line-delim regexp))
        (bol-pf-p (eq (pf-kind pf) :bol))
        (pos start)
        (copy-start start)
        (jit-sap (re-jit-sap regexp))
        (jit-pf-sap (re-jit-pf-sap regexp))
        (jit-pf-skip (re-jit-pf-skip regexp)))
    (declare (type fixnum pos copy-start jit-pf-skip)
             (type (unsigned-byte 8) delim)
             (type (or null sb-sys:system-area-pointer) jit-sap jit-pf-sap))
    (sb-sys:with-pinned-objects (regs)
      (let ((regs-sap (sb-sys:vector-sap regs)))
        (declare (ignorable regs-sap))
        (loop while (< pos end)
              for cand of-type fixnum =
                (prefilter-candidate-sap regexp sap pos end pos end end)
              do (when (or (< cand 0) (>= cand end))
                   (return))
                 (multiple-value-bind (line-start cend rec-end)
                     (%line-bounds sap pos cand cand end delim)
                   (declare (type fixnum line-start cend rec-end))
                   (when (%candidate-line-matches-p
                          regexp bol-pf-p jit-sap jit-pf-sap jit-pf-skip sap
                          cand line-start cend regs regs-sap)
                     (cond
                       (keep-matching-p
                        (slab-append-sap out-slab sap line-start rec-end))
                       (t
                        (when (> line-start copy-start)
                          (slab-append-sap out-slab sap copy-start line-start))
                        (setf copy-start rec-end))))
                   (setf pos rec-end)))))
    (unless keep-matching-p
      (%slab-keep-rest out-slab sap start end copy-start))))

(defun %filter-chunk-by-line (regexp keep-matching-p sap start end out-slab regs)
  "Filter SAP[START..END) with REGEXP by matching each line in turn."
  (declare (type compiled-regexp regexp)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type out-slab out-slab)
           (type fixnum-vector regs)
           (optimize (speed 3) (safety 0)))
  (let ((delim (re-line-delim regexp))
        (pos start)
        (copy-start start))
    (declare (type fixnum pos copy-start)
             (type (unsigned-byte 8) delim))
    (loop while (< pos end)
          for nl of-type fixnum = (simd-find-u8-sap-forward sap pos end delim)
          for cend of-type fixnum = (if (< nl 0) end nl)
          for rec-end of-type fixnum = (if (< nl 0) end (1+ nl))
          for matched = (search-sap regexp sap pos cend pos cend cend regs)
          for keep = (if keep-matching-p matched (not matched))
          do (unless keep
               (when (> pos copy-start)
                 (slab-append-sap out-slab sap copy-start pos))
               (setf copy-start rec-end))
             (setf pos rec-end))
    (%slab-keep-rest out-slab sap start end copy-start)))

(defun sed-filter-chunk (regexp keep-matching-p sap start end out-slab regs)
  "Filter lines in SAP[START..END) matching REGEXP, appending kept lines to OUT-SLAB."
  (declare (type compiled-regexp regexp)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type out-slab out-slab)
           (type fixnum-vector regs)
           (optimize (speed 3) (safety 0)))
  (when (>= start end)
    (return-from sed-filter-chunk nil))
  (let* ((pf (re-prefilter regexp))
         (lit (pure-literal-p regexp (re-line-delim regexp))))
    (cond
      ;; Direct SIMD literal filter (/ERROR/d, -n /ERROR/p, /ERROR/w file)
      ((and lit (or (= (length lit) 1) (eq (pf-kind pf) :literal)))
       (%filter-chunk-literal regexp lit pf keep-matching-p sap start end out-slab))
      ;; Prefiltered regex filter with JIT prefix fusion
      ((and pf (not (eq (pf-kind pf) :none)))
       (%filter-chunk-prefiltered regexp pf keep-matching-p sap start end out-slab
                                  regs))
      (t
       (%filter-chunk-by-line regexp keep-matching-p sap start end out-slab regs)))))

(defun sed-filter-sap-parallel (regexp keep-matching-p sap len out-fd
                                &key (threads (min 8 (ncpus)))
                                     release-mmap-p)
  "Execute single-regex line filter over SAP[0..LEN) in parallel."
  (declare (type compiled-regexp regexp)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%run-wave-chunks
   sap 0 len (re-line-delim regexp) threads out-fd
   (lambda () (make-regexp-registers regexp))
   (lambda (s cstart cend slab regs)
     (sed-filter-chunk regexp keep-matching-p s cstart cend slab regs))
   :release-mmap-p release-mmap-p
   :bandwidth-bound-p nil
   :slab-init-cap (if keep-matching-p (* 64 1024) +wave-slab-init-bytes+)
   :max-workers (if (pure-literal-p regexp (re-line-delim regexp)) 4 threads)))

;;; Fast y/// transliteration path

(defun sed-translit-chunk (sap start end out-slab lut contiguous-p range-lo range-hi range-delta)
  "Transliterate SAP[START..END) directly into OUT-SLAB via SIMD range shift or 256B LUT."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end range-delta)
           (type out-slab out-slab)
           (type ub8-vector lut)
           (type (unsigned-byte 8) range-lo range-hi)
           (optimize (speed 3) (safety 0))
           ;; The SAP is boxed at the full call to the SIMD kernel.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (- end start)))
    (declare (type fixnum n))
    (when (<= n 0)
      (return-from sed-translit-chunk nil))
    (let* ((dst-start (slab-len out-slab)))
      (declare (type fixnum dst-start))
      (slab-ensure out-slab n)
      (let ((buf (slab-buf out-slab)))
        (declare (type ub8-vector buf))
        (sb-sys:with-pinned-objects (buf)
          (let ((dst (sb-sys:sap+ (sb-sys:vector-sap buf) dst-start)))
            (if contiguous-p
                (simd-translit-range-sap sap dst start end
                                         range-lo
                                         (logand (- range-hi range-lo) #xff)
                                         (logand range-delta #xff))
                (let ((i start)
                      (j 0))
                  (declare (type fixnum i j))
                  #+#.(cl:if (cl:eq sb-c:*backend-byte-order* :little-endian) '(and) '(or))
                  (loop while (<= (+ i 8) end)
                        do (setf (sb-sys:sap-ref-64 dst j)
                                 (%swar-pack-u8-lut lut sap i))
                           (incf i 8)
                           (incf j 8))
                  (loop while (< i end)
                        do (setf (sb-sys:sap-ref-8 dst j)
                                 (aref lut (sb-sys:sap-ref-8 sap i)))
                           (incf i)
                           (incf j)))))))
      (setf (slab-len out-slab) (+ dst-start n)))))

(defun sed-translit-sap-parallel (sap len delim lut contiguous-p range-lo range-hi range-delta
                                  out-fd &key (threads (min 8 (ncpus)))
                                              release-mmap-p)
  "Execute byte/ASCII y/// over SAP[0..LEN) in wave-buffered parallel batches."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads range-delta)
           (type (unsigned-byte 8) delim range-lo range-hi)
           (type ub8-vector lut)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((simd-bw-p (and contiguous-p (tier-shuffle-p (simd-tier)))))
    (%run-wave-chunks
     sap 0 len delim (max 1 threads) out-fd
     (lambda () nil)
     (lambda (s cstart cend slab wstate)
       (declare (ignore wstate))
       (sed-translit-chunk s cstart cend slab lut contiguous-p
                           range-lo range-hi range-delta))
     :release-mmap-p release-mmap-p
     :bandwidth-bound-p simd-bw-p
     :max-workers (if simd-bw-p 4 8))))

;;; Fast address short-circuits: -n N,Mp, -n $p, N,Ms///

(defun %find-nth-delim-forward (sap start end delim target-count)
  "Find byte offset immediately after the TARGET-COUNT-th DELIM in SAP[START..END).
Returns (VALUES OFFSET REMAINING-COUNT)."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end target-count)
           (type (unsigned-byte 8) delim)
           (optimize (speed 3) (safety 1)))
  (simd-find-nth-u8-sap-forward sap start end delim target-count))

(defun %resolve-lines-serial (sap len delim need1 need2)
  "The byte range of the lines after the first NEED1 lines, up to the line
NEED2, of the memory at SAP that is LEN bytes long with lines ending in DELIM,
found from the start in one thread.  Return its start and end."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len need1 need2)
           (type (unsigned-byte 8) delim))
  (multiple-value-bind (off1 rem1)
      (if (zerop need1)
          (values 0 0)
          (%find-nth-delim-forward sap 0 len delim need1))
    (declare (type fixnum off1 rem1))
    (if (and (plusp need1) (or (plusp rem1) (>= off1 len)))
        (values len len)
        (values off1 (%find-nth-delim-forward sap off1 len delim
                                              (- need2 need1))))))

(defun %count-wave (sap win-start wchunks step len delim counts)
  "Count the DELIM bytes in each of the WCHUNKS chunks of STEP bytes from
WIN-START of the memory at SAP, which is LEN bytes long, in parallel, and put
the counts in COUNTS."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum win-start wchunks step len)
           (type (unsigned-byte 8) delim)
           (type fixnum-vector counts))
  (multiple-value-bind (actual err)
      (run-parallel
       wchunks
       (lambda (tid actual-nthreads buf-sap)
         (declare (ignore buf-sap))
         (loop for c of-type fixnum from tid below wchunks by actual-nthreads
               for s of-type fixnum = (+ win-start (the fixnum (* c step)))
               for e of-type fixnum = (min len (+ s step))
               do (setf (aref counts c)
                        (if (< s e) (simd-count-u8-sap sap s e delim) 0)))))
    (declare (ignore actual))
    (when err
      (error err))))

(defstruct (line-search (:conc-name ls-) (:copier nil))
  "How far the search for a range of lines has come: the DELIM bytes CUM before
the chunk that is looked at, and the start OFF1 and end OFF2 of the range, where
OFF1 is negative until it is found."
  (cum 0 :type fixnum)
  (off1 0 :type fixnum)
  (off2 0 :type fixnum))

(defun %line-search-bounds (ls len)
  "The start and the end of the range that the line search LS found, or
LEN twice if it did not find the start.  LEN is the length of the memory."
  (declare (type line-search ls)
           (type fixnum len))
  (let ((off1 (ls-off1 ls)))
    (if (< off1 0)
        (values len len)
        (values off1 (max off1 (ls-off2 ls))))))

(defun %search-wave (ls sap counts wchunks win-start step len delim need1
                     need2)
  "Look for the start and the end of the lines in the WCHUNKS chunks of a wave
that begin at WIN-START, which have the DELIM counts COUNTS, and note what is
found in the line search LS.  NEED1 and NEED2 are how many delimiters come
before the range and before its end.  The other arguments are those of
%COUNT-WAVE.  Return true when the end has been found."
  (declare (type line-search ls)
           (type sb-sys:system-area-pointer sap)
           (type fixnum-vector counts)
           (type fixnum wchunks win-start step len need1 need2)
           (type (unsigned-byte 8) delim))
  (dotimes (c wchunks nil)
    (let* ((cnt (aref counts c))
           (cum (ls-cum ls))
           (next-cum (+ cum cnt))
           (cs (+ win-start (the fixnum (* c step))))
           (ce (min len (+ cs step))))
      (declare (type fixnum cnt cum next-cum cs ce))
      (when (and (< (ls-off1 ls) 0) (>= next-cum need1))
        (setf (ls-off1 ls)
              (%find-nth-delim-forward sap cs ce delim (- need1 cum))))
      (when (>= next-cum need2)
        (setf (ls-off2 ls)
              (%find-nth-delim-forward sap cs ce delim (- need2 cum)))
        (return t))
      (setf (ls-cum ls) next-cum))))

(defun sed-resolve-line-bounds-sap (sap len delim n1 n2
                                    &key (threads (min 8 (ncpus)))
                                         release-mmap-p)
  "Return the start and the end of the bytes of the lines N1 to N2, counted
from 1 and including both, of the memory at SAP that is LEN bytes long, with
lines ending in DELIM.  THREADS count the delimiters of a large range."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len n1 n2 threads)
           (type (unsigned-byte 8) delim)
           (ignore release-mmap-p)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((need1 (1- n1))
        (need2 n2))
    (declare (type fixnum need1 need2))
    (cond
      ((or (<= len 0) (> n1 n2))
       (values len len))
      ((or (< len +parallel-min-size+) (<= need2 4096) (<= threads 1))
       (%resolve-lines-serial sap len delim need1 need2))
      (t
       (let* ((workers (min (max 1 threads) 4))
              (est-bytes (min len (max (* 4 1024 1024)
                                       (ash (min need2
                                                 (ash most-positive-fixnum -6))
                                            6))))
              (raw-step (max (* 512 1024)
                             (min (* 4 1024 1024)
                                  (ceiling est-bytes workers))))
              (step (logand (+ raw-step 4095) (lognot 4095)))
              (counts (make-array workers :element-type 'fixnum
                                          :initial-element 0))
              (ls (make-line-search :off1 (if (zerop need1) 0 -1)
                                    :off2 len)))
         (declare (type fixnum workers est-bytes raw-step step))
         (ignore-errors (%madvise sap est-bytes +madv-hugepage+))
         (loop for win-start of-type fixnum = 0
                 then (+ win-start (* wchunks step))
               for wchunks of-type fixnum
                 = (min workers (ceiling (- len win-start) step))
               while (< win-start len)
               do (%count-wave sap win-start wchunks step len delim counts)
                  (when (%search-wave ls sap counts wchunks win-start step
                                      len delim need1 need2)
                    (return (%line-search-bounds ls len)))
               finally (return (%line-search-bounds ls len))))))))

(defun %write-sap-streaming (out-fd sap start end &key release-mmap-p in-fd)
  "Write SAP[START..END) to OUT-FD."
;; Uses copy_file_range(2) when IN-FD is given
;; and supported, a single full-write when RELEASE-MMAP-P is nil, or 2 MiB chunks
;; with MADV_DONTNEED when RELEASE-MMAP-P is true.
  (declare (type fixnum out-fd start end)
           (type sb-sys:system-area-pointer sap)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (<= end start)
    (return-from %write-sap-streaming nil))
  (when in-fd
    (multiple-value-bind (copied-p err)
        (copy-fd-range (the fixnum in-fd) start out-fd (- end start))
      (when copied-p
        (return-from %write-sap-streaming err))))
  (unless release-mmap-p
    (return-from %write-sap-streaming
      (full-write out-fd (sb-sys:sap+ sap start) (- end start))))
  (loop with pos of-type fixnum = start
        with released-to of-type fixnum = (logand (+ start 4095) (lognot 4095))
        with chunk of-type fixnum = (* 2 1024 1024)
        while (< pos end)
        for next of-type fixnum = (min end (+ pos chunk))
        do (let ((werr (full-write out-fd (sb-sys:sap+ sap pos) (- next pos))))
             (when werr (return-from %write-sap-streaming werr)))
           (setf released-to (%release-mmap-prefix sap released-to next)
                 pos next)
        finally (return nil)))

(defun sed-head-sap (sap len delim n1 n2 out-fd
                     &key (threads (min 8 (ncpus))) release-mmap-p in-fd)
  "Execute -n 'N1,N2p' or Nq in bounded time by locating only lines N1..N2."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len n1 n2 out-fd threads))
  (multiple-value-bind (off1 off2)
      (sed-resolve-line-bounds-sap sap len delim n1 n2
                                   :threads (min threads 4)
                                   :release-mmap-p release-mmap-p)
    (declare (type fixnum off1 off2))
    (if (> off2 off1)
        (%write-sap-streaming out-fd sap off1 off2
                              :release-mmap-p release-mmap-p
                              :in-fd in-fd)
        nil)))

(defun sed-last-line-start-sap (sap len delim)
  "Return the byte offset where the last record in SAP[0..LEN) begins."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len)
           (type (unsigned-byte 8) delim)
           (optimize (speed 3) (safety 0)))
  (when (<= len 0)
    (return-from sed-last-line-start-sap 0))
  (let ((search-end (if (= (sb-sys:sap-ref-8 sap (1- len)) delim) (1- len) len)))
    (declare (type fixnum search-end))
    (if (<= search-end 0)
        0
        (let ((prev (simd-find-u8-sap-backward sap 0 search-end delim)))
          (declare (type fixnum prev))
          (if (< prev 0) 0 (1+ prev))))))

(defun sed-tail-sap (sap len delim out-fd)
  "Execute -n '$p' or '$!d' in O(last line length) via backward delimiter search."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd)
           (type (unsigned-byte 8) delim)
           ;; The SAP is boxed at the full call to FULL-WRITE.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (<= len 0)
    (return-from sed-tail-sap nil))
  (let ((start (sed-last-line-start-sap sap len delim)))
    (declare (type fixnum start))
    (if (> len start)
        (full-write out-fd (sb-sys:sap+ sap start) (- len start))
        nil)))

(defun sed-trim-lines-sap (sap len delim skip-head drop-tail-p out-fd
                           &key (threads (min 8 (ncpus))) release-mmap-p in-fd)
  "Execute leading/trailing line deletion (1d, 1,Nd, $d, 1d;$d) over SAP[0..LEN)."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len skip-head out-fd threads)
           (type (unsigned-byte 8) delim)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (<= len 0)
    (return-from sed-trim-lines-sap nil))
  (let* ((start (if (plusp skip-head)
                    (nth-value 1 (sed-resolve-line-bounds-sap
                                  sap len delim 1 skip-head
                                  :threads threads
                                  :release-mmap-p release-mmap-p))
                    0))
         (end (if drop-tail-p
                  (sed-last-line-start-sap sap len delim)
                  len)))
    (declare (type fixnum start end))
    (when (> end start)
      (%write-sap-streaming out-fd sap start end
                            :release-mmap-p release-mmap-p
                            :in-fd in-fd))))

(defun sed-not-last-subst-sap (spec sap len out-fd
                               &key (threads (ncpus)) (last-file-p t) release-mmap-p)
  "Execute `$!s///` over SAP[0..LEN). Substitutes [0..last-line-start) in parallel
and streams the untouched last line when LAST-FILE-P is true."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (<= len 0)
    (return-from sed-not-last-subst-sap nil))
  (let ((split (if last-file-p
                   (sed-last-line-start-sap sap len (sspec-line-delim spec))
                   len)))
    (declare (type fixnum split))
    (when (plusp split)
      (let ((werr (sed-subst-slice-parallel spec sap 0 split out-fd
                                            :threads threads
                                            :release-mmap-p release-mmap-p)))
        (when werr
          (return-from sed-not-last-subst-sap werr))))
    (when (< split len)
      (%write-sap-streaming out-fd sap split len :release-mmap-p release-mmap-p))))

(defstruct (quit-scan (:conc-name qs-) (:copier nil)
                      (:constructor make-quit-scan
                          (regexp sap delim chunks hit-starts hit-ends
                           first-box)))
  "The state of the parallel search for the first line that a regexp matches,
in the CHUNKS of the memory at SAP: the line that matched in each chunk, as
start and end offsets in HIT-STARTS and HIT-ENDS, and in FIRST-BOX the lowest
chunk with a hit so far, which later chunks need not scan."
  (regexp nil :type compiled-regexp)
  (sap nil :type sb-sys:system-area-pointer)
  (delim 10 :type (unsigned-byte 8))
  (chunks #() :type simple-vector)
  (hit-starts nil :type fixnum-vector)
  (hit-ends nil :type fixnum-vector)
  (first-box nil :type simple-vector))

(declaim (inline %qs-first-hit-chunk))
(defun %qs-first-hit-chunk (qs)
  "The lowest chunk of the quit scan QS with a hit so far."
  (declare (type quit-scan qs))
  (the fixnum (svref (qs-first-box qs) 0)))

(defun %qs-note-hit (qs idx line-start line-end)
  "Note that the chunk IDX of the quit scan QS has a match in the line from
LINE-START to LINE-END, and make it the first hit chunk if it is the lowest."
  (declare (type quit-scan qs)
           (type fixnum idx line-start line-end))
  (setf (aref (qs-hit-starts qs) idx) line-start
        (aref (qs-hit-ends qs) idx) line-end)
  (loop with box = (qs-first-box qs)
        for old of-type fixnum = (%qs-first-hit-chunk qs)
        while (< idx old)
        until (eq old (sb-ext:cas (svref box 0) old idx))))

(defun %qs-scan-chunk (qs idx regs)
  "Look in the chunk IDX of the quit scan QS for the first line that its regexp
matches, until a lower chunk has one.  REGS holds the match."
  (declare (type quit-scan qs)
           (type fixnum idx)
           (type fixnum-vector regs))
  (loop with regexp = (qs-regexp qs)
        with sap = (qs-sap qs)
        with delim = (qs-delim qs)
        with range = (svref (qs-chunks qs) idx)
        with cstart of-type fixnum = (the fixnum (car range))
        with cend of-type fixnum = (the fixnum (cdr range))
        with pos of-type fixnum = cstart
        while (and (< pos cend) (< idx (%qs-first-hit-chunk qs)))
        for cand of-type fixnum =
          (prefilter-candidate-sap regexp sap pos cend cstart cend cend)
        do (when (< cand 0) (return))
           (multiple-value-bind (line-start text-end line-end)
               (%line-bounds sap cstart cand cand cend delim)
             (declare (type fixnum line-start text-end line-end))
             (let ((m (if (<= cand text-end)
                          (%match-in-sap-raw regexp sap cand line-start
                                             text-end text-end regs)
                          -1)))
               (declare (type fixnum m))
               (when (>= m 0)
                 (%qs-note-hit qs idx line-start line-end)
                 (return))
               ;; No match: go on after the failed position.
               (let ((fail-at (if (<= m -3) (- -3 m) cand)))
                 (declare (type fixnum fail-at))
                 (setf pos (if (>= fail-at text-end)
                               line-end
                               (1+ fail-at))))))))

(defun %qs-scan-serial (qs)
  "Scan the chunks of the quit scan QS in order, in this thread."
  (declare (type quit-scan qs))
  (let ((regs (make-regexp-registers (qs-regexp qs))))
    (dotimes (i (length (qs-chunks qs)))
      (when (< i (%qs-first-hit-chunk qs))
        (%qs-scan-chunk qs i regs)))))

(defun %qs-scan-parallel (qs workers)
  "Scan the chunks of the quit scan QS with WORKERS threads."
  (declare (type quit-scan qs)
           (type fixnum workers))
  (let ((nchunks (length (qs-chunks qs))))
    (run-parallel
     (min nchunks workers)
     (lambda (tid actual buf-sap)
       (declare (ignore buf-sap))
       (loop with regs = (make-regexp-registers (qs-regexp qs))
             for i of-type fixnum from tid below nchunks by actual
             while (< i (%qs-first-hit-chunk qs))
             do (%qs-scan-chunk qs i regs))))))

(defun sed-quit-regex-sap (regexp sap len out-fd
                           &key (threads (ncpus)) quiet-p quit-before-p
                                release-mmap-p)
  "Run `/RE/q', or `/RE/Q' with QUIT-BEFORE-P, on the memory at SAP that is LEN
bytes long, and write the output to OUT-FD unless QUIET-P.  THREADS search for
the first matching line in parallel.  Return the errno of a failed write, and
whether a line matched."
  (declare (type compiled-regexp regexp)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads))
  (when (<= len 0)
    (return-from sed-quit-regex-sap (values nil nil)))
  (let* ((workers (max 1 threads))
         (delim (re-line-delim regexp))
         (chunks (compute-line-chunks sap len workers delim))
         (nchunks (length chunks))
         (qs (make-quit-scan
              regexp sap delim chunks
              (make-array nchunks :element-type 'fixnum :initial-element -1)
              (make-array nchunks :element-type 'fixnum :initial-element -1)
              (make-array 1 :initial-element nchunks))))
    (declare (type fixnum nchunks))
    (if (or (= nchunks 1) (<= workers 1))
        (%qs-scan-serial qs)
        (%qs-scan-parallel qs workers))
    (let ((best (%qs-first-hit-chunk qs)))
      (declare (type fixnum best))
      (flet ((write-prefix (end)
               (%write-sap-streaming out-fd sap 0 end
                                     :release-mmap-p release-mmap-p)))
        (if (< best nchunks)
            (let ((cut (aref (if quit-before-p
                                 (qs-hit-starts qs)
                                 (qs-hit-ends qs))
                             best)))
              (declare (type fixnum cut))
              (values (unless (or quiet-p (<= cut 0))
                        (write-prefix cut))
                      t))
            (values (unless quiet-p
                      (write-prefix len))
                    nil))))))

(declaim (inline %next-step-line %skip-delims-sap))
(defun %next-step-line (lno start step)
  (declare (type fixnum lno start step)
           (optimize (speed 3) (safety 0)))
  (cond
    ((zerop start)
     (let ((rem (mod lno step)))
       (if (zerop rem) lno (the fixnum (+ lno (- step rem))))))
    ((<= lno start) start)
    (t
     (let ((rem (mod (- lno start) step)))
       (if (zerop rem) lno (the fixnum (+ lno (- step rem))))))))

(defun %skip-delims-sap (sap pos end delim skip)
  "Advance POS past SKIP occurrences of DELIM in SAP[POS..END).
Returns new byte offset (< END), or -1 if fewer than SKIP delimiters remain
or the target line begins at/past END."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum pos end skip)
           (type (unsigned-byte 8) delim)
           (optimize (speed 3) (safety 0)))
  (cond
    ((<= skip 0) (if (< pos end) pos -1))
    ((= skip 1)
     (let ((nl (simd-find-u8-sap-forward sap pos end delim)))
       (declare (type fixnum nl))
       (if (or (< nl 0) (>= (1+ nl) end)) -1 (1+ nl))))
    (t
     (multiple-value-bind (off rem)
         (simd-find-nth-u8-sap-forward sap pos end delim skip)
       (declare (type fixnum off rem))
       (if (or (plusp rem) (>= off end)) -1 off)))))

(defmacro do-step-targets ((next-pos sap pos end delim target lno) &body body)
  "Run BODY for each line a step selects, with NEXT-POS bound to the offset
where the line TARGET starts in SAP[POS..END).  LNO is the number of the line
at POS.  BODY updates POS, LNO and TARGET.  The loop ends when no target line
is left."
  `(loop
     (let ((,next-pos (%skip-delims-sap ,sap ,pos ,end ,delim (- ,target ,lno))))
       (declare (type fixnum ,next-pos))
       (when (< ,next-pos 0)
         (return))
       ,@body)))

(defstruct (writev-queue (:conc-name wq-) (:copier nil)
                         (:constructor make-writev-queue
                             (sap out-fd iov-sap release-mmap-p)))
  "Pieces of the memory at SAP that wait to be written to OUT-FD with one
writev(2), in the iovec array at IOV-SAP: how many there are, how many bytes,
and how much of the memory is released if RELEASE-MMAP-P."
  (sap nil :type sb-sys:system-area-pointer)
  (out-fd 0 :type fixnum)
  (iov-sap nil :type sb-sys:system-area-pointer)
  (release-mmap-p nil)
  (iov-cnt 0 :type fixnum)
  (queued 0 :type fixnum)
  (released-to 0 :type fixnum))

(declaim (inline make-writev-queue %wq-flush %wq-push %wq-copy-span))
(defun %wq-flush (wq done-pos)
  "Write what the writev queue WQ holds.  DONE-POS is how far the memory has
been queued.  Return a write errno, or NIL."
  (declare (type writev-queue wq)
           (type fixnum done-pos))
  (when (plusp (wq-iov-cnt wq))
    (let ((werr (full-writev (wq-out-fd wq) (wq-iov-sap wq) (wq-iov-cnt wq))))
      (setf (wq-iov-cnt wq) 0
            (wq-queued wq) 0)
      (cond (werr
             werr)
            ((wq-release-mmap-p wq)
             (setf (wq-released-to wq)
                   (%release-mmap-prefix (wq-sap wq) (wq-released-to wq)
                                         done-pos))
             nil)))))

(defun %wq-push (wq ptr nbytes)
  "Queue the NBYTES bytes at the SAP PTR in the writev queue WQ."
  (declare (type writev-queue wq)
           (type sb-sys:system-area-pointer ptr)
           (type fixnum nbytes))
  (let ((off (ash (wq-iov-cnt wq) 4))
        (iov-sap (wq-iov-sap wq)))
    (declare (type fixnum off))
    (setf (sb-sys:sap-ref-sap iov-sap off) ptr
          (sb-sys:sap-ref-64 iov-sap (+ off 8)) nbytes)
    (incf (wq-iov-cnt wq))
    (incf (wq-queued wq) nbytes)))

(defun %wq-copy-span (wq from to flush-bytes)
  "Queue the memory from FROM to TO in the writev queue WQ.  A span of
FLUSH-BYTES or more is written at once, after what is queued before it.
Return a write errno, or NIL."
  (declare (type writev-queue wq)
           (type fixnum from to flush-bytes))
  (let ((n (- to from)))
    (declare (type fixnum n))
    (cond
      ((>= n flush-bytes)
       (or (%wq-flush wq from)
           (%write-sap-streaming (wq-out-fd wq) (wq-sap wq) from to
                                 :release-mmap-p (wq-release-mmap-p wq))))
      ((plusp n)
       (%wq-push wq (sb-sys:sap+ (wq-sap wq) from) n)
       nil))))

(declaim (inline %step-writev-loop))
(defun %step-writev-loop (wq fsap fline-len len delim start step start-line)
  "Queue the memory of the writev queue WQ, which is LEN bytes long with lines
ending in DELIM, with the file name at FSAP, FLINE-LEN bytes long, after every
STEP lines from the line START.  START-LINE is the number of the first line.
Return a write errno, or NIL."
  (declare (type writev-queue wq)
           (type sb-sys:system-area-pointer fsap)
           (type fixnum fline-len len start step start-line)
           (type (unsigned-byte 8) delim))
  (loop with max-iov of-type fixnum = 512
        with flush-bytes of-type fixnum = (* 4 1024 1024)
        with sap = (wq-sap wq)
        with lno of-type fixnum = start-line
        with target of-type fixnum = (%next-step-line start-line start step)
        with pos of-type fixnum = 0
        with cursor of-type fixnum = 0
        with werr = nil
        for next-pos of-type fixnum
          = (%skip-delims-sap sap pos len delim (- target lno))
        while (>= next-pos 0)
        do (setf pos next-pos
                 lno target
                 ;; The lines up to the target line, then the file name.
                 werr (%wq-copy-span wq cursor pos flush-bytes))
           (when werr
             (return werr))
           (setf cursor pos)
           (%wq-push wq fsap fline-len)
           (when (or (>= (wq-iov-cnt wq) (- max-iov 2))
                     (>= (wq-queued wq) flush-bytes))
             (setf werr (%wq-flush wq cursor))
             (when werr
               (return werr)))
           (incf target step)
        finally
           ;; The lines after the last target line.
           (return (or (%wq-copy-span wq cursor len flush-bytes)
                       (%wq-flush wq len)))))

(defun %sed-step-filename-writev (sap len delim start step start-line out-fd
                                  filename-bytes release-mmap-p)
  "Write the memory at SAP, LEN bytes long with lines ending in DELIM, to
OUT-FD with writev(2), and the file name FILENAME-BYTES after every STEP lines
from the line START, for the script `start~step F'.  START-LINE is the number
of the first line.  The memory is released as it is written if
RELEASE-MMAP-P.  Return a write errno, or NIL."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len start step start-line out-fd)
           (type (unsigned-byte 8) delim)
           (type ub8-vector filename-bytes)
           ;; the iovec array on the stack gives a boxed SAP
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((flen (length filename-bytes))
         (fline (make-array (1+ flen) :element-type '(unsigned-byte 8))))
    (declare (type fixnum flen))
    (replace fline filename-bytes)
    (setf (aref fline flen) delim)
    (sb-sys:with-pinned-objects (fline)
      (sb-alien:with-alien ((iov (array sb-alien:unsigned-char #.(* 512 16))))
        (%step-writev-loop
         (make-writev-queue sap out-fd (sb-alien:alien-sap iov)
                            release-mmap-p)
         (sb-sys:vector-sap fline) (1+ flen) len delim start step
         start-line)))))
(defconstant +sf-delims+ 0)
(defconstant +sf-target+ 1)
(defconstant +sf-iov-cnt+ 2)
(defconstant +sf-queued+ 3)
(defconstant +sf-pending+ 4)
(defconstant +sf-released+ 5)

(declaim (inline %step-fn-worker-loop %step-fn-wait-block
                 %step-fn-flush-iov %step-fn-push-iov))

(defun %step-fn-worker-loop (sap len blk nblocks delim lookahead counts ready ctrl)
  "Worker loop claiming 1 MiB blocks bounded by LOOKAHEAD ahead of CUR-BLOCK."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len blk nblocks lookahead)
           (type (unsigned-byte 8) delim)
           (type fixnum-vector counts)
           (type ub8-vector ready)
           (type simple-vector ctrl)
           (optimize (speed 3) (safety 0)))
  (loop
    (unless (zerop (the fixnum (svref ctrl 2)))
      (return))
    (let ((c (the fixnum (svref ctrl 0))))
      (declare (type fixnum c))
      (when (>= c nblocks)
        (return))
      (if (>= c (+ (the fixnum (svref ctrl 1)) lookahead))
          (sb-thread:thread-yield)
          (when (= c (the fixnum (sb-ext:cas (svref ctrl 0) c (1+ c))))
            (let* ((cs (* c blk))
                   (ce (min len (+ cs blk))))
              (declare (type fixnum cs ce))
              (setf (aref counts c) (simd-count-u8-sap sap cs ce delim))
              (sb-thread:barrier (:write))
              (setf (aref ready c) 1)))))))

(defun %step-fn-wait-block (ready ctrl b)
  "Spin then yield until block B's count is published or CTRL[2] signals abort."
  (declare (type ub8-vector ready)
           (type simple-vector ctrl)
           (type fixnum b)
           (optimize (speed 3) (safety 0)))
  (loop with spins of-type fixnum = 0
        while (and (zerop (aref ready b))
                   (zerop (the fixnum (svref ctrl 2))))
        do (if (< spins 64)
               (progn (sb-ext:spin-loop-hint) (incf spins))
               (sb-thread:thread-yield)))
  (sb-thread:barrier (:read))
  (not (and (zerop (aref ready b))
            (/= (the fixnum (svref ctrl 2)) 0))))

(defun %step-fn-flush-iov (out-fd sap iov-sap st ctrl release-mmap-p done-pos)
  "Flush pending iovec entries in IOV-SAP to OUT-FD and release mmap prefix."
  (declare (type fixnum out-fd done-pos)
           (type sb-sys:system-area-pointer sap iov-sap)
           (type fixnum-vector st)
           (type simple-vector ctrl)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((cnt (aref st +sf-iov-cnt+)))
    (declare (type fixnum cnt))
    (when (plusp cnt)
      (let ((werr (full-writev out-fd iov-sap cnt)))
        (when werr
          (setf (svref ctrl 2) 1)
          (return-from %step-fn-flush-iov werr)))
      (setf (aref st +sf-iov-cnt+) 0
            (aref st +sf-queued+) 0)
      (when release-mmap-p
        (setf (aref st +sf-released+)
              (%release-mmap-prefix sap (aref st +sf-released+) done-pos)))))
  nil)

(defun %step-fn-push-iov (out-fd sap iov-sap st ctrl release-mmap-p ptr nbytes done-pos)
  "Append one iovec span, flushing first if IOV-SAP is near capacity."
  (declare (type fixnum out-fd nbytes done-pos)
           (type sb-sys:system-area-pointer sap iov-sap ptr)
           (type fixnum-vector st)
           (type simple-vector ctrl)
           (optimize (speed 3) (safety 0)))
  (when (>= (aref st +sf-iov-cnt+) 510)
    (let ((werr (%step-fn-flush-iov out-fd sap iov-sap st ctrl release-mmap-p done-pos)))
      (when werr
        (return-from %step-fn-push-iov werr))))
  (let* ((cnt (aref st +sf-iov-cnt+))
         (ioff (ash cnt 4)))
    (declare (type fixnum cnt ioff))
    (setf (sb-sys:sap-ref-sap iov-sap ioff) ptr
          (sb-sys:sap-ref-64 iov-sap (+ ioff 8)) nbytes)
    (setf (aref st +sf-iov-cnt+) (1+ cnt)
          (aref st +sf-queued+) (+ (aref st +sf-queued+) nbytes)))
  nil)

(defun %step-fn-emit-block (out-fd sap cs ce cnt delim step start-line fsap fline-len
                             iov-sap st ctrl release-mmap-p flush-bytes)
  "Emit gaps and filename records for 1 MiB block SAP[CS..CE) using CNT delimiters."
  (declare (type fixnum out-fd cs ce cnt step start-line fline-len flush-bytes)
           (type sb-sys:system-area-pointer sap fsap iov-sap)
           (type (unsigned-byte 8) delim)
           (type fixnum-vector st)
           (type simple-vector ctrl)
           (optimize (speed 3) (safety 0)))
  (let* ((delims-seen (aref st +sf-delims+))
         (end-delims (+ delims-seen cnt))
         (seg-start cs))
    (declare (type fixnum delims-seen end-delims seg-start))
    (when (/= (aref st +sf-pending+) 0)
      (let ((werr (%step-fn-push-iov out-fd sap iov-sap st ctrl release-mmap-p
                                     fsap fline-len cs)))
        (when werr (return-from %step-fn-emit-block werr)))
      (setf (aref st +sf-pending+) 0)
      (incf (aref st +sf-target+) step))
    (when (<= (- (aref st +sf-target+) start-line) end-delims)
      (loop with pos of-type fixnum = cs
            while (<= (- (aref st +sf-target+) start-line) end-delims)
            for need of-type fixnum = (- (- (aref st +sf-target+) start-line) delims-seen)
            for hit of-type fixnum =
              (nth-value 0 (simd-find-nth-u8-sap-forward sap pos ce delim need))
            do (incf delims-seen need)
               (when (> hit seg-start)
                 (let ((werr (%step-fn-push-iov out-fd sap iov-sap st ctrl release-mmap-p
                                                (sb-sys:sap+ sap seg-start)
                                                (- hit seg-start) seg-start)))
                   (when werr (return-from %step-fn-emit-block werr)))
                 (setf seg-start hit))
               (setf pos hit)
               (cond
                 ((< hit ce)
                  (let ((werr (%step-fn-push-iov out-fd sap iov-sap st ctrl release-mmap-p
                                                 fsap fline-len hit)))
                    (when werr (return-from %step-fn-emit-block werr)))
                  (incf (aref st +sf-target+) step))
                 (t
                  (setf (aref st +sf-pending+) 1)
                  (return)))))
    (setf (aref st +sf-delims+) end-delims)
    (when (< seg-start ce)
      (let ((werr (%step-fn-push-iov out-fd sap iov-sap st ctrl release-mmap-p
                                     (sb-sys:sap+ sap seg-start) (- ce seg-start) seg-start)))
        (when werr (return-from %step-fn-emit-block werr))))
    (when (>= (aref st +sf-queued+) flush-bytes)
      (let ((werr (%step-fn-flush-iov out-fd sap iov-sap st ctrl release-mmap-p ce)))
        (when werr (return-from %step-fn-emit-block werr)))))
  nil)

(defstruct (block-pipe (:conc-name bp-) (:copier nil)
                       (:constructor make-block-pipe
                           (sap len delim step start-line out-fd
                            release-mmap-p lease blk nblocks fsap fline-len
                            iov-sap st)))
  "The state of `start~step F' on memory that is read in blocks of BLK bytes:
the memory at SAP, LEN bytes long, with lines ending in DELIM, the STEP, the
number START-LINE of its first line, OUT-FD and RELEASE-MMAP-P to write it,
the worker LEASE that counts the delimiters of the NBLOCKS blocks, and the
file name line at FSAP, FLINE-LEN bytes long.  ST and IOV-SAP are the writer's
counters and iovec array.  COUNTS, READY and CTRL are shared with the workers:
the delimiters of each block, which blocks are counted, and the next block to
claim, the block being written and a flag that stops the workers."
  (sap nil :type sb-sys:system-area-pointer)
  (len 0 :type fixnum)
  (delim 10 :type (unsigned-byte 8))
  (step 1 :type fixnum)
  (start-line 1 :type fixnum)
  (out-fd 0 :type fixnum)
  (release-mmap-p nil)
  (lease nil)
  (blk 0 :type fixnum)
  (nblocks 0 :type fixnum)
  (fsap nil :type sb-sys:system-area-pointer)
  (fline-len 0 :type fixnum)
  (iov-sap nil :type sb-sys:system-area-pointer)
  (st nil :type fixnum-vector)
  (counts (make-array 0 :element-type 'fixnum) :type fixnum-vector)
  (ready (make-array 0 :element-type '(unsigned-byte 8)) :type ub8-vector)
  (ctrl (vector 0 0 0) :type simple-vector)
  (dispatched-p nil)
  (drained-p nil)
  (write-err nil))

(defconstant +block-lookahead+ 8
  "How many blocks the workers may count ahead of the one that is written.")

(defun %bp-start-counters (bp k)
  "Start K workers of the block pipe BP on counting the delimiters of each
block ahead of the writer, which waits for them."
  (declare (type block-pipe bp)
           (type fixnum k))
  (let ((sap (bp-sap bp))
        (len (bp-len bp))
        (blk (bp-blk bp))
        (nblocks (bp-nblocks bp))
        (delim (bp-delim bp))
        (counts (bp-counts bp))
        (ready (bp-ready bp))
        (ctrl (bp-ctrl bp)))
    (dotimes (w (min nblocks k))
      (dispatch-worker
       (bp-lease bp) w
       (lambda (buf-sap)
         (declare (ignore buf-sap))
         (let ((ok nil))
           (unwind-protect
                (progn
                  (%step-fn-worker-loop sap len blk nblocks delim
                                        +block-lookahead+ counts ready ctrl)
                  (setf ok t))
             (unless ok
               (setf (svref ctrl 2) 2))))))
      (setf (bp-dispatched-p bp) t))))

(defun %bp-emit-blocks (bp flush-bytes)
  "Write the blocks of the block pipe BP in order.  Stop at a write error, which
is kept in BP, or when a worker failed.  A span of FLUSH-BYTES is written at
once."
  (declare (type block-pipe bp)
           (type fixnum flush-bytes))
  (let ((ready (bp-ready bp))
        (ctrl (bp-ctrl bp))
        (blk (bp-blk bp))
        (len (bp-len bp)))
    (dotimes (b (bp-nblocks bp))
      (unless (%step-fn-wait-block ready ctrl b)
        (return))
      (let* ((cs (the fixnum (* b blk)))
             (ce (min len (the fixnum (+ cs blk))))
             (werr (%step-fn-emit-block
                    (bp-out-fd bp) (bp-sap bp) cs ce (aref (bp-counts bp) b)
                    (bp-delim bp) (bp-step bp) (bp-start-line bp)
                    (bp-fsap bp) (bp-fline-len bp) (bp-iov-sap bp) (bp-st bp)
                    ctrl (bp-release-mmap-p bp) flush-bytes)))
        (when werr
          (setf (bp-write-err bp) werr)
          (return)))
      (setf (svref ctrl 1) (1+ b)))))

(defun %bp-flush-rest (bp)
  "Write what the block pipe BP still queues, unless it failed to write."
  (declare (type block-pipe bp))
  (unless (bp-write-err bp)
    (let ((werr (%step-fn-flush-iov (bp-out-fd bp) (bp-sap bp) (bp-iov-sap bp)
                                    (bp-st bp) (bp-ctrl bp)
                                    (bp-release-mmap-p bp) (bp-len bp))))
      (when werr
        (setf (bp-write-err bp) werr)))))

(defun %bp-run (bp k)
  "Run the block pipe BP with K workers.  Return a write errno, or NIL."
  (declare (type block-pipe bp)
           (type fixnum k))
  (unwind-protect
       (progn
         (%bp-start-counters bp k)
         (%bp-emit-blocks bp (* 4 1024 1024))
         (%bp-flush-rest bp)
         (setf (svref (bp-ctrl bp) 2) 1)
         (let ((err (wait-lease (bp-lease bp))))
           (setf (bp-drained-p bp) t)
           (when err
             (error err)))
         (bp-write-err bp))
    (when (and (bp-dispatched-p bp) (not (bp-drained-p bp)))
      (setf (svref (bp-ctrl bp) 2) 1)
      (ignore-errors (wait-lease (bp-lease bp))))))

(defun %sed-step-filename-mmap-parallel (sap len delim start step start-line
                                         out-fd filename-bytes threads
                                         release-mmap-p)
  "Write the memory at SAP, LEN bytes long with lines ending in DELIM, to
OUT-FD, with the file name FILENAME-BYTES after every STEP lines from the line
START, for the script `start~step F'.  START-LINE is the number of the first
line.  THREADS, at most four, count the delimiters of blocks of 1 MiB ahead of
the writer, which writes the memory itself with writev(2).  The memory is
released as it is written if RELEASE-MMAP-P.  Return a write errno, or NIL."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len start step start-line out-fd threads)
           (type (unsigned-byte 8) delim)
           (type ub8-vector filename-bytes)
           ;; the iovec array on the stack gives a boxed SAP
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((blk (* 1024 1024))
         (nblocks (ceiling len blk))
         (lease (checkout-workers (min nblocks (min (max 1 threads) 4))))
         (k (lease-worker-count lease))
         (flen (length filename-bytes))
         (fline (make-array (1+ flen) :element-type '(unsigned-byte 8)))
         (init-target (%next-step-line start-line start step))
         (st (make-array 6 :element-type 'fixnum :initial-element 0)))
    (declare (type fixnum blk nblocks k flen init-target)
             (type fixnum-vector st))
    (unwind-protect
         (cond
           ((zerop k)
            (%sed-step-filename-writev sap len delim start step start-line
                                       out-fd filename-bytes release-mmap-p))
           (t
            (replace fline filename-bytes)
            (setf (aref fline flen) delim
                  (aref st +sf-target+) init-target
                  (aref st +sf-pending+) (if (= init-target start-line) 1 0))
            (sb-sys:with-pinned-objects (fline)
              (sb-alien:with-alien ((iov (array sb-alien:unsigned-char
                                                #.(* 512 16))))
                (let ((bp (make-block-pipe
                           sap len delim step start-line out-fd release-mmap-p
                           lease blk nblocks (sb-sys:vector-sap fline)
                           (1+ flen) (sb-alien:alien-sap iov) st)))
                  (setf (bp-counts bp) (make-array nblocks
                                                   :element-type 'fixnum
                                                   :initial-element 0)
                        (bp-ready bp) (make-array nblocks
                                                  :element-type
                                                  '(unsigned-byte 8)
                                                  :initial-element 0))
                  (%bp-run bp k))))))
      (release-workers lease))))

(defmacro select-in-mask/tier (tier (m cnt base) (rem line-start) (slab in-sap step)
                               &body after-select)
  "Select the lines of `start~step' that end in a vector/word, and add them to
the slab SLAB of the memory at IN-SAP.  M has a lane bit set for each delimiter
in the vector/word at BASE, and CNT is the number of them."
  (let ((shift (the (integer 0 3) (tier-lane-shift tier))))
    `(cond
       ((zerop ,cnt))
       ((and (plusp ,rem) (< ,cnt ,rem))
        (decf ,rem ,cnt))
       (t
        (loop with bits-left of-type fixnum = ,cnt
              while (plusp ,m)
              do (cond
                   ((zerop ,rem)
                    ;; The line that ends at this delimiter is selected.
                    (let ((nl (+ ,base (ash (the (mod 64) (ftzcnt ,m))
                                            ,(- shift)))))
                      (declare (type fixnum nl))
                      (slab-append-sap ,slab ,in-sap ,line-start (1+ nl))
                      (setf ,line-start (1+ nl)
                            ,rem (1- ,step)))
                    (setf ,m (logand ,m (1- ,m)))
                    (decf bits-left)
                    ,@after-select)
                   ((< bits-left ,rem)
                    (decf ,rem bits-left)
                    (return))
                   (t
                    ;; Drop REM - 1 delimiters; the next one ends a line that
                    ;; is not selected.
                    (loop repeat (1- ,rem)
                          do (setf ,m (logand ,m (1- ,m))))
                    (setf ,line-start (1+ (+ ,base (ash (the (mod 64)
                                                             (ftzcnt ,m))
                                                        ,(- shift))))
                          ,m (logand ,m (1- ,m)))
                    (decf bits-left ,rem)
                    (setf ,rem 0))))))))

(defmacro select-in-mask ((m cnt base) (rem line-start) (slab in-sap step)
                          &body after-select)
  `(select-in-mask/tier ,(simd-tier) (,m ,cnt ,base) (,rem ,line-start)
                        (,slab ,in-sap ,step) ,@after-select))

(defmacro %define-sed-step-small-span-tiers ()
  `(progn
     ,@(loop for tier in (compiled-tiers)
             for fn-name = (%tier-fn-name '%sed-step-small-span tier)
             collect
             `(defun ,fn-name (in-sap cs ce delim start step lno slab
                               &optional out-fd (flush-at (* 1024 1024))
                                         release-mmap-p)
                (declare (type sb-sys:system-area-pointer in-sap)
                         (type fixnum cs ce start step lno flush-at)
                         (type (unsigned-byte 8) delim)
                         (type out-slab slab)
                         (optimize (speed 3) (safety 0) (debug 0)))
                (when (>= cs ce)
                  (return-from ,fn-name nil))
                (let* ((rem (- (%next-step-line lno start step) lno))
                       (line-start cs)
                       (i cs)
                       (released-to (logand (+ cs 4095) (lognot 4095))))
                  (declare (type fixnum rem line-start i released-to))
                  (flet ((maybe-flush (done-pos)
                           (declare (type fixnum done-pos))
                           (when (and out-fd (>= (slab-len slab) flush-at))
                             (let ((werr (%flush-slab (the fixnum out-fd) slab)))
                               (when werr
                                 (return-from ,fn-name werr)))
                             (slab-reset slab)
                             (when release-mmap-p
                               (setf released-to
                                     (%release-mmap-prefix in-sap released-to done-pos))))))
                    (declare (inline maybe-flush))
                    (do-delimiter-masks/tier ,tier (m base) (in-sap i ce delim)
                      (let ((cnt (fpopcount m)))
                        (select-in-mask/tier ,tier (m cnt base) (rem line-start) (slab in-sap step)
                          (maybe-flush line-start))))
                    (loop while (< i ce)
                          do (when (= (sb-sys:sap-ref-8 in-sap i) delim)
                               (cond
                                 ((zerop rem)
                                  (slab-append-sap slab in-sap line-start (1+ i))
                                  (setf line-start (1+ i)
                                        rem (1- step))
                                  (maybe-flush line-start))
                                 (t
                                  (decf rem)
                                  (when (zerop rem)
                                    (setf line-start (1+ i))))))
                             (incf i))
                    (when (and (zerop rem) (< line-start ce))
                      (slab-append-sap slab in-sap line-start ce))
                    (when (and out-fd (plusp (slab-len slab)))
                      (let ((werr (%flush-slab (the fixnum out-fd) slab)))
                        (when werr
                          (return-from ,fn-name werr)))
                      (slab-reset slab))
                    nil))))))

(%define-sed-step-small-span-tiers)

(define-tiered-dispatch %sed-step-small-span
    (in-sap cs ce delim start step lno slab
     &optional out-fd (flush-at (* 1024 1024)) release-mmap-p)
  :doc "Add to SLAB the lines selected by `-n start~step p' with STEP up to 32, from
the lines CS to CE of the memory at IN-SAP, whose first line is LNO and which
end in DELIM.  Write SLAB to OUT-FD, if it is given, whenever it has FLUSH-AT
bytes, and release the memory written if RELEASE-MMAP-P.  Return a write
errno, or NIL."
  :declarations ((declare (type sb-sys:system-area-pointer in-sap)
                          (type fixnum cs ce start step lno flush-at)
                          (type (unsigned-byte 8) delim)
                          (type out-slab slab))))

(defun %sed-step-chunk-jump (in-sap cs ce delim start step lno slab filename-bytes quiet-p)
  "Jumping or small-step SIMD extractor over line-aligned SAP[CS..CE) from 1-based LNO."
  (declare (type sb-sys:system-area-pointer in-sap)
           (type fixnum cs ce start step lno)
           (type (unsigned-byte 8) delim)
           (type out-slab slab)
           (optimize (speed 3) (safety 0)))
  (when (and (null filename-bytes) (<= step 32))
    (%sed-step-small-span in-sap cs ce delim start step lno slab)
    (return-from %sed-step-chunk-jump nil))
  (let ((target (%next-step-line lno start step))
        (pos cs)
        (cursor cs))
    (declare (type fixnum target pos cursor))
    (flet ((print-file-names ()
             ;; Put the file name before each target line, and keep the
             ;; lines between them unless QUIET-P.
             (let ((fbytes (the ub8-vector filename-bytes)))
               (do-step-targets (next-pos in-sap pos ce delim target lno)
                 (setf pos next-pos
                       lno target)
                 (unless quiet-p
                   (when (> pos cursor)
                     (slab-append-sap slab in-sap cursor pos))
                   (setf cursor pos))
                 (slab-append-u8 slab fbytes)
                 (slab-append-byte slab delim)
                 (incf target step))
               (unless quiet-p
                 (if (= cursor cs)
                     (slab-set-passthrough slab in-sap cs ce)
                     (slab-append-sap slab in-sap cursor ce)))))
           (print-target-lines ()
             ;; Keep only the target lines.
             (do-step-targets (next-pos in-sap pos ce delim target lno)
               (let* ((nl (simd-find-u8-sap-forward in-sap next-pos ce delim))
                      (le (if (< nl 0) ce (1+ nl))))
                 (declare (type fixnum nl le))
                 (slab-append-sap slab in-sap next-pos le)
                 (setf pos le
                       lno (1+ target)
                       target (+ target step))
                 (when (>= pos ce)
                   (return))))))
      (if filename-bytes
          (print-file-names)
          (print-target-lines)))))

(defun %sed-step-serial (sap len delim start step start-line out-fd
                         filename-bytes quiet-p release-mmap-p)
  "Single-pass step executor: writev for large-step F, SIMD bitmask for small-step p,
and jumping skip for large-step p."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len start step start-line out-fd)
           (type (unsigned-byte 8) delim)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and filename-bytes (not quiet-p) (>= step 16))
    (return-from %sed-step-serial
      (%sed-step-filename-writev sap len delim start step start-line out-fd
                                 filename-bytes release-mmap-p)))
  (let* ((flush-at (* 1024 1024))
         (slab (make-out-slab :init-cap (min flush-at (max 4096 len)) :allow-pass nil)))
    (declare (type fixnum flush-at))
    (when (and (null filename-bytes) (<= step 32))
      (return-from %sed-step-serial
        (%sed-step-small-span sap 0 len delim start step start-line slab
                              out-fd flush-at release-mmap-p)))
    (let ((lno start-line)
          (target (%next-step-line start-line start step))
          (pos 0)
          (cursor 0)
          (released-to 0))
      (declare (type fixnum lno target pos cursor released-to))
      (flet ((flush-now (done-pos)
               (let ((werr (%flush-slab out-fd slab)))
                 (when werr
                   (return-from %sed-step-serial werr)))
               (slab-reset slab)
               (when release-mmap-p
                 (setf released-to (%release-mmap-prefix sap released-to done-pos)))))
        (flet ((print-file-names ()
                 ;; Put the file name before each target line, and write the
                 ;; lines between them unless QUIET-P.
                 (let ((fbytes (the ub8-vector filename-bytes)))
                   (do-step-targets (next-pos sap pos len delim target lno)
                     (setf pos next-pos
                           lno target)
                     (unless quiet-p
                       (when (> pos cursor)
                         (slab-append-sap slab sap cursor pos))
                       (setf cursor pos))
                     (slab-append-u8 slab fbytes)
                     (slab-append-byte slab delim)
                     (when (>= (slab-len slab) flush-at)
                       (flush-now pos))
                     (incf target step)))
                 (when (plusp (slab-len slab))
                   (flush-now cursor))
                 (when (and (not quiet-p) (< cursor len))
                   (%write-sap-streaming out-fd sap cursor len
                                         :release-mmap-p release-mmap-p)))
               (print-target-lines ()
                 ;; Write only the target lines.
                 (do-step-targets (next-pos sap pos len delim target lno)
                   (let* ((nl (simd-find-u8-sap-forward sap next-pos len delim))
                          (le (if (< nl 0) len (1+ nl))))
                     (declare (type fixnum nl le))
                     (slab-append-sap slab sap next-pos le)
                     (when (>= (slab-len slab) flush-at)
                       (flush-now le))
                     (setf pos le
                           lno (1+ target)
                           target (+ target step))
                     (when (>= pos len)
                       (return))))
                 (when (plusp (slab-len slab))
                   (flush-now len))
                 nil))
          (if filename-bytes
              (print-file-names)
              (print-target-lines)))))))

(defun sed-step-sap (sap len delim start step out-fd
                     &key (threads (ncpus)) (start-line 1)
                          filename-bytes quiet-p release-mmap-p)
  "One-pass writev/SIMD or two-pass parallel fast path for `-n start~step p`
and `start~step F`."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum len start step out-fd threads start-line)
           (type (unsigned-byte 8) delim)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (<= len 0)
    (return-from sed-step-sap nil))
  (when (and filename-bytes (not quiet-p) (>= step 16)
             (> threads 1) (>= len +parallel-min-size+))
    (return-from sed-step-sap
      (%sed-step-filename-mmap-parallel sap len delim start step start-line out-fd
                                        filename-bytes threads release-mmap-p)))
  (when (or (<= threads 1)
            (< len +parallel-min-size+)
            (and filename-bytes (not quiet-p) (>= step 16)))
    (return-from sed-step-sap
      (%sed-step-serial sap len delim start step start-line out-fd
                        filename-bytes quiet-p release-mmap-p)))
  (let* ((workers (min (max 1 threads) 4))
         (chunks (compute-line-chunks sap len workers delim))
         (nchunks (length chunks))
         (counts (make-array nchunks :element-type 'fixnum :initial-element 0)))
    (declare (type simple-vector chunks)
             (type fixnum-vector counts))
    (when (= nchunks 1)
      (return-from sed-step-sap
        (%sed-step-serial sap len delim start step start-line out-fd
                          filename-bytes quiet-p release-mmap-p)))
    (run-parallel
     (min nchunks workers)
     (lambda (tid actual buf-sap)
       (declare (ignore buf-sap))
       (loop for i of-type fixnum from tid below nchunks by actual
             for r = (svref chunks i)
             for s of-type fixnum = (car r)
             for e of-type fixnum = (cdr r)
             for c of-type fixnum = (simd-count-u8-sap sap s e delim)
             do (when (and (= i (1- nchunks)) (> e s)
                           (/= (sb-sys:sap-ref-8 sap (1- e)) delim))
                  (incf c))
                (setf (aref counts i) c))))
    (let ((acc start-line)
          (chunk-meta (make-hash-table :test 'eql)))
      (declare (type fixnum acc))
      (dotimes (i nchunks)
        (let ((cnt (aref counts i)))
          (setf (gethash (car (svref chunks i)) chunk-meta) (cons acc cnt))
          (incf acc cnt)))
      (%run-wave-chunks
       sap 0 len delim workers out-fd
       (lambda () nil)
       (lambda (in-sap cs ce slab wstate)
         (declare (ignore wstate)
                  (type sb-sys:system-area-pointer in-sap)
                  (type fixnum cs ce)
                  (type out-slab slab))
         (let* ((meta (the cons (gethash cs chunk-meta)))
                (lno (the fixnum (car meta)))
                (cnt (the fixnum (cdr meta)))
                (first-hit (%next-step-line lno start step)))
           (declare (type fixnum lno cnt first-hit))
           (if (>= first-hit (+ lno cnt))
               (when (and filename-bytes (not quiet-p))
                 (slab-set-passthrough slab in-sap cs ce))
               (%sed-step-chunk-jump in-sap cs ce delim start step lno slab
                                     filename-bytes quiet-p))))
       :release-mmap-p release-mmap-p
       :bandwidth-bound-p nil
       :slab-init-cap (if (and filename-bytes (not quiet-p))
                          +wave-slab-init-bytes+
                          (* 64 1024))
       :max-workers 4
       :pre-chunks chunks))))

(defun sed-range-subst-sap (spec sap len n1 n2 out-fd
                            &key (threads (min 8 (ncpus)))
                                 release-mmap-p)
  "Execute N1,N2s/// by copying prefix/suffix untouched and substituting SAP[OFF1..OFF2)."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len n1 n2 out-fd threads)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((delim (sspec-line-delim spec))
        (quiet-p (sspec-quiet-p spec)))
    (multiple-value-bind (off1 off2)
        (sed-resolve-line-bounds-sap sap len delim n1 n2
                                     :threads threads
                                     :release-mmap-p release-mmap-p)
      (declare (type fixnum off1 off2))
      (when (and (not quiet-p) (plusp off1))
        (let ((werr (%write-sap-streaming out-fd sap 0 off1
                                          :release-mmap-p release-mmap-p)))
          (when werr (return-from sed-range-subst-sap werr))))
      (when (> off2 off1)
        (let ((werr (sed-subst-slice-parallel spec sap off1 off2 out-fd
                                              :threads threads
                                              :release-mmap-p release-mmap-p)))
          (when werr (return-from sed-range-subst-sap werr))))
      (when (and (not quiet-p) (< off2 len))
        (let ((werr (%write-sap-streaming out-fd sap off2 len
                                          :release-mmap-p release-mmap-p)))
          (when werr (return-from sed-range-subst-sap werr))))
      nil)))

;;; Fast parallel w (/RE/w file and s///w file)

(defun sed-filter-write-sap (regexp negate-p quiet-p write-path sap len out-fd
                             &key (threads (min 8 (ncpus)))
                                  release-mmap-p)
  "Execute `/RE/w file` (or `/RE/!w file`) in parallel with buffered writes."
  (declare (type compiled-regexp regexp)
           (type string write-path)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((wfd (handler-case
                 (sb-posix:open write-path
                                (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-trunc)
                                #o666)
               (sb-posix:syscall-error (e)
                 (return-from sed-filter-write-sap (sb-posix:syscall-errno e))))))
    (unwind-protect
         (progn
           (when (<= len 0)
             (return-from sed-filter-write-sap nil))
           (%run-wave-chunks
            sap 0 len (re-line-delim regexp) threads out-fd
            (lambda () (make-regexp-registers regexp))
            (lambda (s cs ce slab regs)
              (sed-filter-chunk regexp (not negate-p) s cs ce (slab-aux slab) regs)
              (unless quiet-p
                (slab-set-passthrough slab s cs ce)))
            :aux-out-fd wfd
            :release-mmap-p release-mmap-p
            :bandwidth-bound-p (not (null (pure-literal-p regexp (re-line-delim regexp))))))
      (ignore-errors (sb-posix:close wfd)))))

;;; The chunk functions for `s///w file`.  Each line that the substitution
;;; changes is written to AUX-SLAB, which goes to the file, and copied to SLAB
;;; unless the command is quiet and has no p flag.

(declaim (inline %copy-changed-line))
(defun %copy-changed-line (spec slab aux-slab from)
  "Copy what was written to AUX-SLAB since offset FROM to SLAB, if the command
prints the lines it changes."
  (declare (type subst-spec spec)
           (type out-slab slab aux-slab)
           (type fixnum from))
  (when (or (not (sspec-quiet-p spec)) (sspec-print-p spec))
    (slab-append-u8-slice slab (slab-buf aux-slab) from (slab-len aux-slab))))

(defun %subst-write-chunk-literal (spec in-sap cs ce slab aux-slab regs)
  "The chunk of `s///w file` for a plain string pattern: find it with SIMD."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer in-sap)
           (type fixnum cs ce)
           (type out-slab slab aux-slab)
           (type fixnum-vector regs)
           (optimize (speed 3) (safety 0)))
  (let* ((regexp (sspec-regexp spec))
         (literal (sspec-literal spec))
         (pat-len (length literal))
         (rare-a (sspec-rare-a spec))
         (rare-b (sspec-rare-b spec))
         (case-fold (sspec-case-fold spec))
         (rep-bytes (sspec-rep-bytes spec))
         (rep-ops (sspec-rep-ops spec))
         (dynamic-rep-p (sspec-dynamic-rep-p spec))
         (global-p (sspec-global-p spec))
         (quiet-p (sspec-quiet-p spec))
         (delim (sspec-line-delim spec))
         (utf8 (and regexp (re-utf8 regexp)))
         (pos cs)
         (cursor cs)
         (lit-limit (if (= pat-len 1) ce (- (+ ce 1) pat-len))))
    (declare (type ub8-vector literal rep-bytes)
             (type fixnum pat-len rare-a rare-b pos cursor lit-limit)
             (type (unsigned-byte 8) delim))
    (macrolet ((find-lit (from limit)
                 `(%find-literal-sap in-sap ,from ,limit literal pat-len
                                     rare-a rare-b case-fold))
               (emit-replacement-to-aux (ms me)
                 `(if dynamic-rep-p
                      (progn
                        (setf (aref regs 0) ,ms
                              (aref regs 1) ,me)
                        (emit-replacement aux-slab in-sap rep-ops regs utf8))
                      (slab-append-u8 aux-slab rep-bytes))))
      (loop
        (let ((hit (if (< pos lit-limit) (find-lit pos lit-limit) -1)))
          (declare (type fixnum hit))
          (when (< hit 0)
            (unless quiet-p
              (%slab-keep-rest slab in-sap cs ce cursor))
            (return))
          ;; The line with the match, as LS..LE.  The text after the match
          ;; ends at LCE, before the delimiter.
          (multiple-value-bind (ls lce le)
              (%line-bounds in-sap pos hit (+ hit pat-len) ce delim)
            (declare (type fixnum ls lce le))
            (let ((after (+ hit pat-len))
                  (w0 (slab-len aux-slab)))
            (declare (type fixnum after w0))
            (unless quiet-p
              (when (> ls cursor)
                (slab-append-sap slab in-sap cursor ls)))
            ;; Write the changed line to AUX-SLAB, then copy it to SLAB.
            (slab-append-sap aux-slab in-sap ls hit)
            (emit-replacement-to-aux hit after)
            (let ((lcur after))
              (declare (type fixnum lcur))
              (when global-p
                (loop with llim of-type fixnum = (if (= pat-len 1) lce (- (+ lce 1) pat-len))
                      while (< lcur llim)
                      for nh of-type fixnum = (find-lit lcur llim)
                      while (>= nh 0)
                      do (let ((na (+ nh pat-len)))
                           (declare (type fixnum na))
                           (slab-append-sap aux-slab in-sap lcur nh)
                           (emit-replacement-to-aux nh na)
                           (setf lcur na))))
              (slab-append-sap aux-slab in-sap lcur le))
            (%copy-changed-line spec slab aux-slab w0)
            (setf cursor le
                  pos le))))))))

(defun %subst-write-chunk-regexp (spec in-sap cs ce slab aux-slab regs)
  "The chunk of `s///w file` for a regexp or a character class run.  With a
prefilter, find the candidate lines with SIMD and match only those."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer in-sap)
           (type fixnum cs ce)
           (type out-slab slab aux-slab)
           (type fixnum-vector regs)
           (optimize (speed 3) (safety 0)))
  (let* ((re (sspec-regexp spec))
         (cr (sspec-charset-run spec))
         (quiet-p (sspec-quiet-p spec))
         (delim (sspec-line-delim spec))
         (pf (and re (re-prefilter re)))
         (has-pf (and re (null cr)
                      (not (re-can-be-null re))
                      pf (not (eq (pf-kind pf) :none))))
         (pos cs)
         (cursor cs))
    (declare (type (unsigned-byte 8) delim)
             (type fixnum pos cursor))
    (labels ((change-line (ls le)
               ;; Substitute in the line LS..LE, and keep what lies between
               ;; the last change and this line.
               (declare (type fixnum ls le))
               (let ((w0 (slab-len aux-slab)))
                 (declare (type fixnum w0))
                 (unless quiet-p
                   (when (> ls cursor)
                     (slab-append-sap slab in-sap cursor ls)))
                 (sed-subst-chunk spec in-sap ls le aux-slab regs)
                 (%copy-changed-line spec slab aux-slab w0)
                 (setf cursor le)))
             (visit-candidate-line ()
               ;; Return NIL when no candidate line is left.
               (let ((cand (prefilter-candidate-sap re in-sap pos ce cs ce ce)))
                 (declare (type fixnum cand))
                 (when (or (< cand 0) (>= cand ce))
                   (return-from visit-candidate-line nil))
                 (multiple-value-bind (ls lce le)
                     (%line-bounds in-sap pos cand cand ce delim)
                   (declare (type fixnum ls lce le))
                   (when (search-sap re in-sap (min cand lce) lce ls lce lce regs)
                     (change-line ls le))
                   (setf pos le)
                   t)))
             (visit-line ()
               (let* ((nl (simd-find-u8-sap-forward in-sap pos ce delim))
                      (lce (if (< nl 0) ce nl))
                      (le (if (< nl 0) ce (1+ nl)))
                      (matched (if (and cr (null (cr-utf8-syntax cr)))
                                   (>= (simd-find-charset-run-start-sap
                                        in-sap pos lce cr)
                                       0)
                                   (and re
                                        (search-sap re in-sap pos lce
                                                    pos lce lce regs)))))
                 (declare (type fixnum nl lce le))
                 (when matched
                   (change-line pos le))
                 (setf pos le))))
      (loop while (< pos ce)
            do (if has-pf
                   (unless (visit-candidate-line)
                     (return))
                   (visit-line)))
      (unless quiet-p
        (%slab-keep-rest slab in-sap cs ce cursor)))))

(defun sed-subst-write-chunk (spec in-sap cs ce slab aux-slab regs)
  "Execute `s///w file` over line-aligned SAP[CS..CE), writing transformed
output to SLAB and matched substituted lines to AUX-SLAB."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer in-sap)
           (type fixnum cs ce)
           (type out-slab slab aux-slab)
           (type fixnum-vector regs)
           (optimize (speed 3) (safety 0)))
  (when (< cs ce)
    (if (and (not (sspec-regex-p spec)) (null (sspec-charset-run spec)))
        (%subst-write-chunk-literal spec in-sap cs ce slab aux-slab regs)
        (%subst-write-chunk-regexp spec in-sap cs ce slab aux-slab regs))))

(defun sed-subst-write-sap (spec sap len out-fd
                            &key (threads (min 8 (ncpus)))
                                 release-mmap-p)
  "Execute `s///w file` in parallel with buffered binary writes for stdout and file."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((fname (the string (sspec-write-file spec)))
         (wfd (handler-case
                  (sb-posix:open fname
                                 (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-trunc)
                                 #o666)
                (sb-posix:syscall-error (e)
                  (return-from sed-subst-write-sap (sb-posix:syscall-errno e))))))
    (unwind-protect
         (progn
           (when (<= len 0)
             (return-from sed-subst-write-sap nil))
           (%run-wave-chunks
            sap 0 len (sspec-line-delim spec) threads out-fd
            (lambda ()
              (if (sspec-regex-p spec)
                  (make-regexp-registers (sspec-regexp spec))
                  (make-array 2 :element-type 'fixnum :initial-element -1)))
            (lambda (s cs ce slab regs)
              (sed-subst-write-chunk spec s cs ce slab (slab-aux slab) regs))
            :aux-out-fd wfd
            :release-mmap-p release-mmap-p
            :bandwidth-bound-p (and (not (sspec-regex-p spec))
                                    (null (sspec-charset-run spec)))))
      (ignore-errors (sb-posix:close wfd)))))

;;; Parallel 2-address regex ranges (/RE1/,/RE2/s///, /RE1/,/RE2/d, -n '/RE1/,/RE2/p')

(declaim (inline %re-find-matching-line-forward))
(defun %re-find-matching-line-forward (re lit bol-p has-pf sap pos ce cs delim regs)
  "Find the first line starting in SAP[POS..CE) (POS at line start) matching RE.
Returns (VALUES MATCHED-P LINE-START LINE-CONTENT-END LINE-END)."
  (declare (type compiled-regexp re)
           (type sb-sys:system-area-pointer sap)
           (type fixnum pos ce cs)
           (type (unsigned-byte 8) delim)
           (type fixnum-vector regs)
           (optimize (speed 3) (safety 0)))
  (cond
    (has-pf
     (loop while (< pos ce)
           for cand of-type fixnum = (prefilter-candidate-sap re sap pos ce cs ce ce)
           do (when (or (< cand 0) (>= cand ce))
                (return (values nil ce ce ce)))
              (let* ((prev-nl (if (= cand pos)
                                  -1
                                  (simd-find-u8-sap-backward sap pos cand delim)))
                     (ls (if (< prev-nl 0) pos (1+ prev-nl)))
                     (nl (simd-find-u8-sap-forward sap cand ce delim))
                     (lce (if (< nl 0) ce nl))
                     (le (if (< nl 0) ce (1+ nl)))
                     (hit (cond
                            (lit t)
                            ((and (<= cand lce)
                                  (>= (%match-sap re sap cand ls lce lce regs) 0))
                             t)
                            (bol-p nil)
                            ((< cand lce)
                             (not (null (search-sap
                                    re sap (%next-start nil sap (re-utf8 re) cand lce)
                                    lce ls lce lce regs))))
                            (t nil))))
                (declare (type fixnum prev-nl ls nl lce le))
                (when hit
                  (return (values t ls lce le)))
                (setf pos le))
           finally (return (values nil ce ce ce))))
    (t
     (loop while (< pos ce)
           for nl of-type fixnum = (simd-find-u8-sap-forward sap pos ce delim)
           for lce of-type fixnum = (if (< nl 0) ce nl)
           for le of-type fixnum = (if (< nl 0) ce (1+ nl))
           do (when (search-sap re sap pos lce pos lce lce regs)
                (return (values t pos lce le)))
              (setf pos le)
           finally (return (values nil ce ce ce))))))

(defun %regex-range-simulate-window (re1 lit1 bol1 pf1 re2 lit2 bol2 pf2
                                     sap wstart ce delim regs init0 init1)
  "Simulate 2-state entry vector (INIT0, INIT1) over line-aligned SAP[WSTART..CE).
Returns (VALUES EXIT0 EXIT1)."
  (declare (type compiled-regexp re1 re2)
           (type sb-sys:system-area-pointer sap)
           (type fixnum wstart ce)
           (type (unsigned-byte 8) delim)
           (type fixnum-vector regs)
           (optimize (speed 3) (safety 0)))
  (let ((pos wstart)
        (s0 init0)
        (s1 init1))
    (declare (type fixnum pos))
    (loop while (< pos ce)
          do (if (not (eq s0 s1))
                 (multiple-value-bind (hit1 ls1 lce1 le1)
                     (%re-find-matching-line-forward
                      re1 lit1 bol1 pf1 sap pos ce wstart delim regs)
                   (declare (ignore lce1))
                   (let ((lim2 (if hit1 le1 ce)))
                     (declare (type fixnum lim2))
                     (multiple-value-bind (hit2 ls2 lce2 le2)
                         (%re-find-matching-line-forward
                          re2 lit2 bol2 pf2 sap pos lim2 wstart delim regs)
                       (declare (ignore lce2))
                       (cond
                         ((and (not hit1) (not hit2))
                          (return))
                         ((and hit1 (or (not hit2) (< ls1 ls2)))
                          (setf s0 t s1 t pos le1))
                         ((and hit2 (or (not hit1) (< ls2 ls1)))
                          (setf s0 nil s1 nil pos le2))
                         (t
                          ;; Both RE1 and RE2 matched on the same line: flip states.
                          (setf s0 (not s0) s1 (not s1) pos le1))))))
                 (if s0
                     (multiple-value-bind (hit2 ls2 lce2 le2)
                         (%re-find-matching-line-forward
                          re2 lit2 bol2 pf2 sap pos ce wstart delim regs)
                       (declare (ignore ls2 lce2))
                       (unless hit2 (return))
                       (setf s0 nil s1 nil pos le2))
                     (multiple-value-bind (hit1 ls1 lce1 le1)
                         (%re-find-matching-line-forward
                          re1 lit1 bol1 pf1 sap pos ce wstart delim regs)
                       (declare (ignore ls1 lce1))
                       (unless hit1 (return))
                       (setf s0 t s1 t pos le1)))))
    (values s0 s1)))

(defun %resolve-regex-range-entries (re1 re2 sap chunks delim workers)
  "Compute exact boolean entry-active state for each chunk in CHUNKS in parallel."
  (declare (type compiled-regexp re1 re2)
           (type sb-sys:system-area-pointer sap)
           (type simple-vector chunks)
           (type (unsigned-byte 8) delim)
           (type fixnum workers)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((nchunks (length chunks))
         (lit1 (pure-literal-p re1 delim))
         (pf-obj1 (re-prefilter re1))
         (bol1 (eq (pf-kind pf-obj1) :bol))
         (pf1 (and (not (re-can-be-null re1)) (not (eq (pf-kind pf-obj1) :none))))
         (lit2 (pure-literal-p re2 delim))
         (pf-obj2 (re-prefilter re2))
         (bol2 (eq (pf-kind pf-obj2) :bol))
         (pf2 (and (not (re-can-be-null re2)) (not (eq (pf-kind pf-obj2) :none))))
         (exit0 (make-array nchunks :element-type '(unsigned-byte 8) :initial-element 0))
         (exit1 (make-array nchunks :element-type '(unsigned-byte 8) :initial-element 1))
         (todo (max 0 (1- nchunks))))
    (declare (type fixnum nchunks todo))
    (when (plusp todo)
      (run-parallel
       (min workers todo)
       (lambda (tid actual buf-sap)
         (declare (ignore buf-sap))
         (let ((regs (make-regexp-registers re1)))
           (when (< (length regs) (length (make-regexp-registers re2)))
             (setf regs (make-regexp-registers re2)))
           (loop for c of-type fixnum from tid below todo by actual
                 for r = (svref chunks c)
                 for cs of-type fixnum = (car r)
                 for ce of-type fixnum = (cdr r)
                 do (when (< cs ce)
                      (let* ((g (- ce 4096))
                             (w (if (<= g cs)
                                    cs
                                    (let ((p (simd-find-u8-sap-backward sap cs g delim)))
                                      (if (< p 0) cs (1+ p))))))
                        (declare (type fixnum g w))
                        (multiple-value-bind (e0 e1)
                            (%regex-range-simulate-window
                             re1 lit1 bol1 pf1 re2 lit2 bol2 pf2
                             sap w ce delim regs nil t)
                          (cond
                            ((eq e0 e1)
                             (let ((v (if e0 1 0)))
                               (setf (aref exit0 c) v
                                     (aref exit1 c) v)))
                            ((> w cs)
                             (multiple-value-bind (p0 p1)
                                 (%regex-range-simulate-window
                                  re1 lit1 bol1 pf1 re2 lit2 bol2 pf2
                                  sap cs w delim regs nil t)
                               (setf (aref exit0 c) (if (if p0 e1 e0) 1 0)
                                     (aref exit1 c) (if (if p1 e1 e0) 1 0))))
                            (t
                             (setf (aref exit0 c) (if e0 1 0)
                                   (aref exit1 c) (if e1 1 0))))))))))))
    (let ((entries (make-array nchunks :initial-element nil))
          (cur nil))
      (dotimes (i todo entries)
        (setf (svref entries i) cur)
        (setf cur (= 1 (if cur (aref exit1 i) (aref exit0 i)))))
      (when (plusp nchunks)
        (setf (svref entries (1- nchunks)) cur))
      entries)))

(defun sed-regex-range-subst-chunk (re1 re2 neg spec sap cs ce entry-active slab regs)
  "Execute `/RE1/,/RE2/s///` (or `!s///`) over line-aligned SAP[CS..CE)
starting from ENTRY-ACTIVE. Returns updated EXIT-ACTIVE state."
  (declare (type compiled-regexp re1 re2)
           (type subst-spec spec)
           (type sb-sys:system-area-pointer sap)
           (type fixnum cs ce)
           (type out-slab slab)
           (type fixnum-vector regs)
           (optimize (speed 3) (safety 0)))
  (when (>= cs ce)
    (return-from sed-regex-range-subst-chunk entry-active))
  (let* ((delim (sspec-line-delim spec))
         (quiet-p (sspec-quiet-p spec))
         (lit1 (pure-literal-p re1 delim))
         (pf1 (and (not (re-can-be-null re1)) (not (eq (pf-kind (re-prefilter re1)) :none))))
         (bol1 (eq (pf-kind (re-prefilter re1)) :bol))
         (lit2 (pure-literal-p re2 delim))
         (pf2 (and (not (re-can-be-null re2)) (not (eq (pf-kind (re-prefilter re2)) :none))))
         (bol2 (eq (pf-kind (re-prefilter re2)) :bol))
         (active entry-active)
         (pos cs)
         (cursor cs)
         (saved-pass (slab-allow-pass slab)))
    (declare (type (unsigned-byte 8) delim)
             (type fixnum pos cursor))
    (flet ((emit-span (s e transform-p)
             (declare (type fixnum s e))
             (when (< s e)
               (if transform-p
                   (progn
                     (setf (slab-allow-pass slab) (and saved-pass (= s cs) (= e ce)))
                     (sed-subst-chunk spec sap s e slab regs)
                     (setf (slab-allow-pass slab) saved-pass))
                   (unless quiet-p
                     (if (and (= s cs) (= e ce))
                         (slab-set-passthrough slab sap s e)
                         (slab-append-sap slab sap s e)))))))
      (loop while (< pos ce)
            do (if (not active)
                   (multiple-value-bind (hit ls lce le)
                       (%re-find-matching-line-forward
                        re1 lit1 bol1 pf1 sap pos ce cs delim regs)
                     (declare (ignore lce))
                     (cond
                       ((not hit)
                        (emit-span cursor ce neg)
                        (setf cursor ce pos ce))
                       (t
                        (emit-span cursor ls neg)
                        (setf cursor ls
                              pos le
                              active t))))
                   (multiple-value-bind (hit ls lce le)
                       (%re-find-matching-line-forward
                        re2 lit2 bol2 pf2 sap pos ce cs delim regs)
                     (declare (ignore ls lce))
                     (cond
                       ((not hit)
                        (emit-span cursor ce (not neg))
                        (setf cursor ce pos ce))
                       (t
                        (emit-span cursor le (not neg))
                        (setf cursor le
                              pos le
                              active nil))))))
      (when (< cursor ce)
        (emit-span cursor ce (if active (not neg) neg)))
      active)))

(defun %run-regex-range-sap (re1 re2 delim sap len out-fd threads release-mmap-p
                             nregs chunk-fn)
  "Shared serial/parallel 2-address regex range driver for /RE1/,/RE2/."
  (declare (type compiled-regexp re1 re2)
           (type (unsigned-byte 8) delim)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads nregs)
           (type function chunk-fn)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (<= len 0)
    (return-from %run-regex-range-sap nil))
  (let* ((workers (max 1 threads))
         (chunks (compute-line-chunks sap len workers delim :start 0))
         (nchunks (length chunks)))
    (declare (type fixnum workers nchunks)
             (type simple-vector chunks))
    (if (or (= nchunks 1) (<= workers 1))
        (let ((slab (make-out-slab
                     :init-cap (min +wave-slab-init-bytes+ (max 4096 len))
                     :allow-pass t))
              (regs (make-array nregs :element-type 'fixnum :initial-element -1))
              (active nil)
              (released-to 0))
          (dotimes (i nchunks nil)
            (let ((r (svref chunks i)))
              (slab-reset slab)
              (setf active (funcall chunk-fn sap (car r) (cdr r) active slab regs))
              (let ((werr (%flush-slab out-fd slab)))
                (when werr (return-from %run-regex-range-sap werr)))
              (when release-mmap-p
                (setf released-to (%release-mmap-prefix sap released-to (cdr r)))))))
        (let* ((entries (%resolve-regex-range-entries re1 re2 sap chunks delim workers))
               (entry-map (make-hash-table :test 'eql)))
          (dotimes (i nchunks)
            (setf (gethash (car (svref chunks i)) entry-map) (svref entries i)))
          (%run-wave-chunks
           sap 0 len delim workers out-fd
           (lambda () (make-array nregs :element-type 'fixnum :initial-element -1))
           (lambda (s cs ce slab regs)
             (funcall chunk-fn s cs ce (gethash cs entry-map) slab regs))
           :release-mmap-p release-mmap-p
           :pre-chunks chunks)))))

(defun sed-regex-range-subst-sap (re1 re2 neg spec sap len out-fd
                                  &key (threads (min 8 (ncpus)))
                                       release-mmap-p)
  "Parallel `/RE1/,/RE2/s///` execution over SAP[0..LEN) using 2-state range
resolution in Pass 1 and double-buffered parallel waves in Pass 2."
  (declare (type compiled-regexp re1 re2)
           (type subst-spec spec)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads))
  (%run-regex-range-sap
   re1 re2 (sspec-line-delim spec) sap len out-fd threads release-mmap-p
   (max (length (make-regexp-registers re1))
        (length (make-regexp-registers re2))
        (if (sspec-regex-p spec)
            (length (make-regexp-registers (sspec-regexp spec)))
            2))
   (lambda (s cs ce entry-active slab regs)
     (sed-regex-range-subst-chunk re1 re2 neg spec s cs ce entry-active slab regs))))

(defun sed-regex-range-filter-chunk (re1 re2 keep-active sap cs ce entry-active slab regs)
  "Execute `/RE1/,/RE2/d` or `-n '/RE1/,/RE2/p'` over line-aligned SAP[CS..CE).
Returns updated EXIT-ACTIVE state."
  (declare (type compiled-regexp re1 re2)
           (type sb-sys:system-area-pointer sap)
           (type fixnum cs ce)
           (type out-slab slab)
           (type fixnum-vector regs)
           (optimize (speed 3) (safety 0)))
  (when (>= cs ce)
    (return-from sed-regex-range-filter-chunk entry-active))
  (let* ((delim (re-line-delim re1))
         (lit1 (pure-literal-p re1 delim))
         (pf1 (and (not (re-can-be-null re1)) (not (eq (pf-kind (re-prefilter re1)) :none))))
         (bol1 (eq (pf-kind (re-prefilter re1)) :bol))
         (lit2 (pure-literal-p re2 delim))
         (pf2 (and (not (re-can-be-null re2)) (not (eq (pf-kind (re-prefilter re2)) :none))))
         (bol2 (eq (pf-kind (re-prefilter re2)) :bol))
         (active entry-active)
         (pos cs)
         (cursor cs))
    (declare (type (unsigned-byte 8) delim)
             (type fixnum pos cursor))
    (flet ((emit-span (s e keep-p)
             (declare (type fixnum s e))
             (when (and keep-p (< s e))
               (if (and (= s cs) (= e ce))
                   (slab-set-passthrough slab sap s e)
                   (slab-append-sap slab sap s e)))))
      (loop while (< pos ce)
            do (if (not active)
                   (multiple-value-bind (hit ls lce le)
                       (%re-find-matching-line-forward
                        re1 lit1 bol1 pf1 sap pos ce cs delim regs)
                     (declare (ignore lce))
                     (cond
                       ((not hit)
                        (emit-span cursor ce (not keep-active))
                        (setf cursor ce pos ce))
                       (t
                        (emit-span cursor ls (not keep-active))
                        (setf cursor ls pos le active t))))
                   (multiple-value-bind (hit ls lce le)
                       (%re-find-matching-line-forward
                        re2 lit2 bol2 pf2 sap pos ce cs delim regs)
                     (declare (ignore ls lce))
                     (cond
                       ((not hit)
                        (emit-span cursor ce keep-active)
                        (setf cursor ce pos ce))
                       (t
                        (emit-span cursor le keep-active)
                        (setf cursor le pos le active nil))))))
      (when (< cursor ce)
        (emit-span cursor ce (if active keep-active (not keep-active))))
      active)))

(defun sed-regex-range-filter-sap (re1 re2 keep-active sap len out-fd
                                   &key (threads (min 8 (ncpus)))
                                        release-mmap-p)
  "Parallel `/RE1/,/RE2/d` and `-n '/RE1/,/RE2/p'` over SAP[0..LEN)."
  (declare (type compiled-regexp re1 re2)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads))
  (%run-regex-range-sap
   re1 re2 (re-line-delim re1) sap len out-fd threads release-mmap-p
   (max (length (make-regexp-registers re1))
        (length (make-regexp-registers re2)))
   (lambda (s cs ce entry-active slab regs)
     (sed-regex-range-filter-chunk re1 re2 keep-active s cs ce entry-active slab regs))))

(defun sed-subst-sap-to-slab (spec sap len)
  "Run SUBST-SPEC on SAP[0..LEN) and return a single UB8-VECTOR of the output."
  (declare (type subst-spec spec)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len))
  ;; In-memory output aggregation.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((slab (make-out-slab :buf (make-array (max 256 len) :element-type '(unsigned-byte 8))))
        (regs (if (sspec-regex-p spec)
                  (make-regexp-registers (sspec-regexp spec))
                  (make-array 2 :element-type 'fixnum :initial-element -1))))
    (sed-subst-chunk spec sap 0 len slab regs)
    (subseq (slab-buf slab) 0 (slab-len slab))))

;;; subst.cl ends here

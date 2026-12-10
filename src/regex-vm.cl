;;; regex-vm.cl --- zero-consing backtracking regexp VM over SAPs and byte vectors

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

;; Zero-consing VM matching directly on raw `sb-sys:system-area-pointer'
;; ranges (mmap chunks or pinned UB8-VECTORs).  Supports both C-locale
;; single-byte mode and UTF-8 multi-byte mode, with vectorized skip-anychar
;; and ASCII skip-charset execution.

;;; Code:

(in-package :sed.api)

(defconstant +vm-stack-size+ 256)
(defconstant +vm-stack-limit+ (ash 1 24))
(defconstant +vm-small-counters+ 16)
(defconstant +vm-small-registers+ 32)

(defconstant +vm-frame-choice+ 0)
(defconstant +vm-frame-register+ 1)
(defconstant +vm-frame-counter+ 2)

(defmacro re-case (op &body clauses)
  (flet ((number-of (name)
           (symbol-value (intern (concatenate 'string "+RE-" (string-upcase (string name)) "+")))))
    `(case ,op
       ,@(loop for (key . body) in clauses
               collect (cons (if (consp key) (mapcar #'number-of key) (number-of key))
                             body))
       (t (error "Not a regexp opcode: ~S" ,op)))))

;;; Charset & word matching helpers

(defun charset-ranges-member (ranges code)
  (declare (type fixnum-vector ranges)
           (type fixnum code)
           (optimize (speed 3) (safety 0)))
  (let ((low 0)
        (high (1- (ash (length ranges) -1))))
    (declare (type fixnum low high))
    (loop for middle of-type fixnum = (ash (+ low high) -1)
          while (<= low high)
          do (cond ((< code (aref ranges (* 2 middle))) (setf high (1- middle)))
                   ((> code (aref ranges (1+ (* 2 middle)))) (setf low (1+ middle)))
                   (t (return t))))))

(declaim (inline vm-ascii-in-charset-p))
(defun vm-ascii-in-charset-p (charset code)
  (declare (type re-charset charset)
           (type fixnum code)
           (optimize (speed 3) (safety 0)))
  (charset-ascii-bit-p charset code))

(defun vm-non-ascii-in-charset-p (charset code original case-fold utf8)
  (declare (type re-charset charset)
           (type fixnum code original)
           (optimize (speed 3) (safety 1)))
  (or (charset-ranges-member (cs-ranges charset) code)
      (and case-fold (/= code original)
           (charset-ranges-member (cs-ranges charset) original))
      (let ((mask (cs-class-mask charset)))
        (declare (type fixnum mask))
        (and (not (zerop mask))
             (loop for class of-type fixnum from 0 to 16
                   thereis (and (logbitp class mask)
                                (or (char-class-p original class utf8)
                                    (and case-fold
                                         (char-class-p code class utf8)))))))))

(declaim (inline vm-charset-matches))
(defun vm-charset-matches (charset code original case-fold utf8)
  (declare (type re-charset charset)
           (type fixnum code original)
           (optimize (speed 3) (safety 0)))
  (let ((inside (if (< code 128)
                    (vm-ascii-in-charset-p charset code)
                    (vm-non-ascii-in-charset-p charset code original case-fold utf8))))
    (if (cs-negated charset)
        (not inside)
        inside)))

;;; UTF-8 backward char lookup (for \b, \<, \> at POS > BEG)

(defun sap-prev-codepoint (sap pos beg utf8)
  "Return the character code immediately preceding POS (>= BEG) in SAP."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum pos beg)
           (optimize (speed 3) (safety 0)))
  (let ((b (sb-sys:sap-ref-8 sap (1- pos))))
    (declare (type (unsigned-byte 8) b))
    (if (or (not utf8) (< b 128))
        b
        (let ((start (max beg (- pos 4))))
          (loop for p of-type fixnum from (1- pos) downto start
                for x of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 sap p)
                while (utf8-cont-p x)
                finally (multiple-value-bind (cp next)
                            (utf8-decode-sap sap p pos)
                          (return (if (= next pos) cp b))))))))

;;; VM state & stack macros

;;; Not trying a choice twice
;;
;; A pattern such as \(a+b*\)*c can fail in as many ways as there are splits of
;; a run.  Without a back-reference or a counter, how a match goes on from an
;; instruction and a position does not depend on how it got there, so where it
;; failed once it need not try again.  Remembering costs, and is done only for a
;; match that has failed often.

(defconstant +vm-memo-after+ 2000
  "The number of failures after which the choices of a match are remembered.")

(defvar *kept-stack* nil
  "A cons of the largest backtracking stack of a search, or nil.")

(defvar *kept-memo* nil
  "A cons of the bit vector of a search and the last bit set in it, or nil.")

(defun fresh-memo ()
  "Return a bit vector with no choice in it, that of the search if it has one."
  (let ((kept *kept-memo*))
    (if (and kept (car kept))
        (let ((bits (car kept)))
          (declare (type simple-bit-vector bits))
          (fill bits 0 :end (1+ (the fixnum (cdr kept))))
          (setf (cdr kept) -1)
          bits)
        (let ((bits (make-array 4096 :element-type 'bit :initial-element 0)))
          (when kept
            (setf (car kept) bits))
          bits))))

(defun make-choice-memo (regexp)
  "Return a bit for each choice of a match of REGEXP, or nil if choices cannot
be told apart by instruction and position."
  (let ((ops (re-ops regexp)))
    (declare (type u32-vector ops))
    (and (zerop (re-counter-count regexp))
         ;; the longest match needs every way to the end
         (not (re-posix regexp))
         (loop with pc of-type fixnum = 0
               while (< pc (length ops))
               for op = (re-word-op (aref ops pc))
               never (= op +re-duplicate+)
               do (incf pc (1+ (the fixnum (svref *re-opcode-extras* op)))))
         (fresh-memo))))

(defmacro with-vm-state (&body body)
  `(let* ((ops (re-ops regexp))
          (consts (re-consts regexp))
          (case-fold (re-case-fold regexp))
          (posix (re-posix regexp))
          (utf8 (re-utf8 regexp))
          (line-delim (re-line-delim regexp))
          (multiline (re-multiline regexp))
          (groups (min (re-group-count regexp) +re-max-regnum+))
          (register-count (* 2 (1+ groups)))
          (counter-count (re-counter-count regexp))
          (first-stack (make-array +vm-stack-size+ :element-type 'fixnum :initial-element 0))
          (stack first-stack)
          (small-counters (make-array +vm-small-counters+ :element-type 'fixnum
                                                          :initial-element 0))
          (counters (if (<= counter-count +vm-small-counters+)
                        small-counters
                        (make-array counter-count :element-type 'fixnum :initial-element 0)))
          (small-registers (make-array +vm-small-registers+ :element-type 'fixnum
                                                            :initial-element 0))
          (sp 0)
          (choice -1)
          (pc 0)
          (pos start)
          (best-end -1)
          (failures 0)
          (memo nil)
          (best-registers nil))
     (declare (type u32-vector ops)
              (type simple-vector consts)
              (type fixnum-vector stack counters registers)
              (type fixnum groups register-count sp choice pc pos best-end)
              (type fixnum failures)
              (type fixnum start beg end stop)
              (dynamic-extent first-stack small-counters small-registers))
     (fill registers -1 :end register-count)
     ,@body))

(defmacro with-vm-stack (&body body)
  `(labels ((reserve (size)
              (declare (type fixnum size))
              (when (> (+ sp size) (length stack))
                (when (> (length stack) +vm-stack-limit+)
                  (error "Stack overflow in regexp matcher"))
                (let* ((kept *kept-stack*)
                       (bigger
                         (if (and kept (> (length (car kept)) (length stack)))
                             (car kept)
                             (make-array (* 2 (length stack))
                                         :element-type 'fixnum
                                         :initial-element 0))))
                  (declare (type fixnum-vector bigger))
                  (when kept
                    (setf (car kept) bigger))
                  (replace bigger stack :end2 sp)
                  (setf stack bigger))))
            (push-choice (address position)
              (declare (type fixnum address position))
              (reserve 4)
              (setf (aref stack sp) choice
                    (aref stack (+ sp 1)) position
                    (aref stack (+ sp 2)) address
                    (aref stack (+ sp 3)) +vm-frame-choice+
                    choice sp)
              (incf sp 4))
            (save-register (number)
              (declare (type fixnum number))
              (when (>= choice 0)
                (reserve 4)
                (setf (aref stack sp) (aref registers (* 2 number))
                      (aref stack (+ sp 1)) (aref registers (1+ (* 2 number)))
                      (aref stack (+ sp 2)) number
                      (aref stack (+ sp 3)) +vm-frame-register+)
                (incf sp 4)))
            (save-counter (number)
              (declare (type fixnum number))
              (when (>= choice 0)
                (reserve 3)
                (setf (aref stack sp) (aref counters number)
                      (aref stack (+ sp 1)) number
                      (aref stack (+ sp 2)) +vm-frame-counter+)
                (incf sp 3)))
            (loop-found-p (address)
              (declare (type fixnum address))
              (let ((frame choice))
                (declare (type fixnum frame))
                (loop while (and (>= frame 0) (= (aref stack (+ frame 1)) pos))
                      do (when (= (aref stack (+ frame 2)) address)
                           (return t))
                         (setf frame (aref stack frame)))))
            (tried-p ()
              ;; was the choice of this instruction at this position taken
              (let ((key (+ (* (- pos start) (length ops)) pc))
                    (bits memo))
                (declare (type fixnum key)
                         (type simple-bit-vector bits))
                (when (>= key (length bits))
                  (let ((bigger (make-array (max (* 2 (length bits)) (1+ key))
                                            :element-type 'bit
                                            :initial-element 0)))
                    (setf bits (replace bigger bits)
                          memo bits)
                    (when *kept-memo*
                      (setf (car *kept-memo*) bits))))
                (let ((kept *kept-memo*))
                  (when (and kept (> key (the fixnum (cdr kept))))
                    (setf (cdr kept) key)))
                (prog1 (= (sbit bits key) 1)
                  (setf (sbit bits key) 1))))
            (restore-register ()
              (decf sp 4)
              (let ((number (aref stack (+ sp 2))))
                (setf (aref registers (* 2 number)) (aref stack sp)
                      (aref registers (1+ (* 2 number))) (aref stack (+ sp 1)))))
            (restore-counter ()
              (decf sp 3)
              (setf (aref counters (aref stack (+ sp 1))) (aref stack sp)))
            (resume-choice ()
              (decf sp 4)
              (let* ((address (aref stack (+ sp 2)))
                     (position (aref stack (+ sp 1)))
                     (word (aref ops address))
                     (op (re-word-op word)))
                (setf choice (aref stack sp)
                      pos position)
                (cond
                  ((= op +re-no-op+) nil)
                  ((= op +re-counter-loop+)
                   (setf pc (+ address (re-signed-32 (aref ops (+ address 3)))))
                   t)
                  (t
                   (when (= op +re-on-failure-jump-nastyloop+)
                     (push-choice (1- address) position))
                   (setf pc (+ address (re-word-operand word)))
                   t))))
            (backtrack ()
              (loop for tag of-type fixnum = (if (zerop sp)
                                                 (return nil)
                                                 (aref stack (1- sp)))
                    do (cond ((= tag +vm-frame-register+) (restore-register))
                             ((= tag +vm-frame-counter+) (restore-counter))
                             ((resume-choice) (return t))))))
     ,@body))

(defmacro with-vm-characters (&body body)
  `(labels ((byte-at (position)
              (declare (type fixnum position))
              (sb-sys:sap-ref-8 sap position))
            (decode-at (position)
              (declare (type fixnum position))
              (let ((b (byte-at position)))
                (if (or (not utf8) (< b 128))
                    (values b (1+ position))
                    (utf8-decode-sap sap position stop))))
            (folded-byte (b)
              (declare (type (unsigned-byte 8) b))
              (if (and case-fold (< b 128))
                  (aref +ascii-fold-table+ b)
                  b))
            (syntax-match-p (class code)
              (declare (type fixnum class code))
              (if (= class +sword+)
                  (word-code-p code utf8)
                  (space-code-p code utf8)))
            (newline-at-p (position)
              (declare (type fixnum position))
              (= (byte-at position) line-delim)))
     (declare (inline byte-at decode-at folded-byte syntax-match-p newline-at-p))
     ,@body))

(defmacro with-vm-strings (&body body)
  `(labels ((literal-end (literal)
              (declare (type ub8-vector literal))
              (let ((length (length literal)))
                (declare (type fixnum length))
                (cond
                  ((not case-fold)
                   (when (> (+ pos length) stop)
                     (return-from literal-end -1))
                   (sb-sys:with-pinned-objects (literal)
                     (let ((lsap (sb-sys:vector-sap literal))
                           (i 0))
                       (declare (type fixnum i))
                       (loop while (<= (+ i 8) length)
                             do (unless (= (sb-sys:sap-ref-64 sap (+ pos i))
                                           (sb-sys:sap-ref-64 lsap i))
                                  (return-from literal-end -1))
                                (incf i 8))
                       (when (<= (+ i 4) length)
                         (unless (= (sb-sys:sap-ref-32 sap (+ pos i))
                                    (sb-sys:sap-ref-32 lsap i))
                           (return-from literal-end -1))
                         (incf i 4))
                       (loop while (< i length)
                             do (unless (= (sb-sys:sap-ref-8 sap (+ pos i))
                                           (sb-sys:sap-ref-8 lsap i))
                                  (return-from literal-end -1))
                                (incf i))
                       (+ pos length))))
                  ((or (not utf8) (every (lambda (b) (< b 128)) literal))
                   (when (> (+ pos length) stop)
                     (return-from literal-end -1))
                   (dotimes (i length (+ pos length))
                     (unless (= (folded-byte (byte-at (+ pos i)))
                                (aref literal i))
                       (return-from literal-end -1))))
                  (t
                   ;; Non-ASCII /I literal: decode UTF-8 codepoints and fold both sides.
                   (sb-sys:with-pinned-objects (literal)
                     (let ((lit-sap (sb-sys:vector-sap literal))
                           (li 0)
                           (si pos))
                       (declare (type fixnum li si))
                       (loop while (< li length)
                             do (when (>= si stop)
                                  (return-from literal-end -1))
                                (let ((lb (aref literal li))
                                      (sb (byte-at si)))
                                  (if (and (< lb 128) (< sb 128))
                                      (progn
                                        (unless (= (folded-byte sb) lb)
                                          (return-from literal-end -1))
                                        (incf li)
                                        (incf si))
                                      (multiple-value-bind (lcp next-li)
                                          (if (< lb 128)
                                              (values lb (1+ li))
                                              (utf8-decode-sap lit-sap li length))
                                        (multiple-value-bind (scp next-si)
                                            (decode-at si)
                                          (unless (= (fold-code scp t t)
                                                     (fold-code lcp t t))
                                            (return-from literal-end -1))
                                          (setf li next-li
                                                si next-si))))))
                       si))))))
            (group-end (number)
              (declare (type fixnum number))
              (let* ((first (aref registers (* 2 number)))
                     (last (aref registers (1+ (* 2 number))))
                     (length (max 0 (- last first))))
                (declare (type fixnum first last length))
                (when (or (< first 0) (< last 0) (> (+ pos length) stop))
                  (return-from group-end -1))
                (if case-fold
                    (dotimes (i length (+ pos length))
                      (unless (= (folded-byte (byte-at (+ pos i)))
                                 (folded-byte (byte-at (+ first i))))
                        (return-from group-end -1)))
                    (dotimes (i length (+ pos length))
                      (unless (= (byte-at (+ pos i)) (byte-at (+ first i)))
                        (return-from group-end -1)))))))
     ,@body))

(defmacro with-vm-conditions (&body body)
  `(labels ((word-before-p ()
              (word-code-p (sap-prev-codepoint sap pos beg utf8) utf8))
            (word-here-p ()
              (multiple-value-bind (cp next) (decode-at pos)
                (declare (ignore next))
                (word-code-p cp utf8)))
            (line-start-p ()
              (or (= pos beg) (and multiline (newline-at-p (1- pos)))))
            (line-end-p ()
              (or (= pos end) (and multiline (newline-at-p pos))))
            (word-boundary-p ()
              (cond ((= pos beg) (and (< pos stop) (word-here-p)))
                    ((= pos end) (word-before-p))
                    (t (not (eq (word-before-p) (word-here-p))))))
            (word-start-p ()
              (and (< pos stop)
                   (word-here-p)
                   (or (= pos beg) (not (word-before-p)))))
            (word-end-p ()
              (and (/= pos beg)
                   (word-before-p)
                   (or (= pos end) (not (word-here-p))))))
     (declare (inline line-start-p line-end-p))
     ,@body))

(defmacro with-vm-results (&body body)
  `(labels ((finish (last)
              (declare (type fixnum last))
              (setf (aref registers 0) start
                    (aref registers 1) last)
              (loop for i of-type fixnum from 1 to groups
                    do (when (or (< (aref registers (* 2 i)) 0)
                                 (< (aref registers (1+ (* 2 i))) 0))
                         (setf (aref registers (* 2 i)) -1
                               (aref registers (1+ (* 2 i))) -1)))
              last)
            (best ()
              (replace registers best-registers :end2 register-count)
              (finish best-end))
            (keep-if-longest ()
              (when (> pos best-end)
                (setf best-end pos
                      best-registers
                      (or best-registers
                          (if (<= register-count +vm-small-registers+)
                              small-registers
                              (make-array register-count :element-type 'fixnum))))
                (replace best-registers registers :end1 register-count)))
            (match-end-here ()
              (cond ((or (not posix) (= pos stop))
                     (finish pos))
                    ((>= choice 0)
                     (keep-if-longest)
                     nil)
                    ((and best-registers (not (> pos best-end)))
                     (best))
                    (t
                     (finish pos))))
            (counter-loop-target (number)
              (declare (type fixnum number))
              (let ((count (aref counters number))
                    (minimum (re-signed-32 (aref ops (+ pc 1))))
                    (maximum (re-signed-32 (aref ops (+ pc 2))))
                    (exit (+ pc (re-signed-32 (aref ops (+ pc 3))))))
                (declare (type fixnum count minimum maximum exit))
                (cond ((< count minimum) (+ pc 4))
                      ((and (>= maximum 0) (>= count maximum)) exit)
                      ((loop-found-p pc) exit)
                      (t (push-choice pc pos)
                         (+ pc 4))))))
     ,@body))

(defmacro vm-dispatch ()
  `(block match
     (macrolet ((require-that (test)
                  `(progn (unless ,test (go fail))
                          (incf pc)))
                (take-to (end-form)
                  `(let ((to ,end-form))
                     (declare (type fixnum to))
                     (when (< to 0) (go fail))
                     (setf pos to)
                     (incf pc))))
       (tagbody
        next
          (let* ((word (aref ops pc))
                 (op (re-word-op word))
                 (operand (re-word-operand word)))
            (declare (type fixnum op operand))
            (re-case op
              (no-op (incf pc))
              (succeed
               (let ((last (match-end-here)))
                 (if last
                     (return-from match last)
                     (go fail))))
              (exactn (take-to (literal-end (svref consts operand))))
              (duplicate (take-to (group-end operand)))
              (anychar
               (when (>= pos stop) (go fail))
               (setf pos (nth-value 1 (decode-at pos)))
               (incf pc))
              (charset
               (when (>= pos stop) (go fail))
               (let ((charset (svref consts operand)))
                 (multiple-value-bind (cp next-pos) (decode-at pos)
                   (let ((folded (fold-code cp case-fold utf8)))
                     (unless (vm-charset-matches charset folded cp case-fold utf8)
                       (go fail)))
                   (setf pos next-pos)
                   (incf pc))))
              (syntaxspec
               (when (>= pos stop) (go fail))
               (multiple-value-bind (cp next-pos) (decode-at pos)
                 (unless (syntax-match-p operand cp) (go fail))
                 (setf pos next-pos)
                 (incf pc)))
              (notsyntaxspec
               (when (>= pos stop) (go fail))
               (multiple-value-bind (cp next-pos) (decode-at pos)
                 (when (syntax-match-p operand cp) (go fail))
                 (setf pos next-pos)
                 (incf pc)))
              ;; Anychar in sed pattern space consumes to STOP (delimiter already excluded).
              (skip-anychar
               (setf pos stop)
               (incf pc))
              ;; Vectorized skip-charset when ASCII-accelerable, else scalar UTF-8/byte loop
              (skip-charset
               (let* ((charset (the re-charset (svref consts operand)))
                      (kind (cs-skip-kind charset)))
                 (when (< pos stop)
                   (case kind
                     (:byte
                      (let ((hit (simd-find-u8-sap-forward
                                  sap pos stop (cs-skip-byte charset))))
                        (declare (type fixnum hit))
                        (setf pos (if (< hit 0) stop hit))))
                     (:lut
                      (let ((hit (simd-find-ascii-lut-sap-forward
                                  sap pos stop (cs-skip-lut-wide charset))))
                        (declare (type fixnum hit))
                        (setf pos (if (< hit 0) stop hit))))
                     (:lut-or-nonascii
                      (let ((hit (simd-find-ascii-lut-or-nonascii-sap-forward
                                  sap pos stop (cs-skip-lut-wide charset))))
                        (declare (type fixnum hit))
                        (setf pos (if (< hit 0) stop hit))))
                     (t
                      (loop while (< pos stop)
                            do (multiple-value-bind (cp next-pos) (decode-at pos)
                                 (let ((folded (fold-code cp case-fold utf8)))
                                   (unless (vm-charset-matches charset folded cp case-fold utf8)
                                     (return)))
                                 (setf pos next-pos)))))))
               (incf pc))
              (skip-syntax
               (when (< pos stop)
                 (let* ((lut (if (= operand +sword+) *word-stop-lut-wide* *space-stop-lut-wide*))
                        (hit (simd-find-ascii-lut-or-nonascii-sap-forward sap pos stop lut)))
                   (declare (type fixnum hit))
                   (setf pos (if (< hit 0) stop hit))
                   (when utf8
                     (loop while (< pos stop)
                           do (multiple-value-bind (cp next-pos) (decode-at pos)
                                (unless (syntax-match-p operand cp) (return))
                                (setf pos next-pos))))))
               (incf pc))
              (skip-notsyntax
               (when (< pos stop)
                 (let ((lut (if (= operand +sword+) *notword-stop-lut-wide* *notspace-stop-lut-wide*)))
                   (if utf8
                       (let ((hit (simd-find-ascii-lut-or-nonascii-sap-forward sap pos stop lut)))
                         (declare (type fixnum hit))
                         (setf pos (if (< hit 0) stop hit))
                         (loop while (< pos stop)
                               do (multiple-value-bind (cp next-pos) (decode-at pos)
                                    (when (syntax-match-p operand cp) (return))
                                    (setf pos next-pos))))
                       (let ((hit (simd-find-ascii-lut-sap-forward sap pos stop lut)))
                         (declare (type fixnum hit))
                         (setf pos (if (< hit 0) stop hit))))))
               (incf pc))
              (start-memory
               (save-register operand)
               (setf (aref registers (* 2 operand)) pos)
               (incf pc))
              (stop-memory
               (setf (aref registers (1+ (* 2 operand))) pos)
               (incf pc))
              (begline (require-that (line-start-p)))
              (endline (require-that (line-end-p)))
              (begbuf (require-that (= pos beg)))
              (endbuf (require-that (= pos end)))
              (wordbound (require-that (word-boundary-p)))
              (notwordbound (require-that (not (word-boundary-p))))
              (wordbeg (require-that (word-start-p)))
              (wordend (require-that (word-end-p)))
              (jump (incf pc operand))
              (on-failure-jump
               (when (and memo (tried-p))
                 (go fail))
               (push-choice pc pos)
               (incf pc))
              (on-failure-jump-loop
               (cond ((loop-found-p pc)
                      (incf pc operand))
                     ((and memo (tried-p))
                      (go fail))
                     (t
                      (push-choice pc pos)
                      (incf pc))))
              (on-failure-jump-nastyloop
               (unless (loop-found-p (1- pc))
                 (when (and memo (tried-p))
                   (go fail))
                 (push-choice pc pos))
               (incf pc))
              (counter-reset
               (save-counter operand)
               (setf (aref counters operand) 0)
               (incf pc))
              (counter-loop
               (setf pc (counter-loop-target operand)))
              (counter-next
               (save-counter operand)
               (incf (aref counters operand))
               (incf pc (re-signed-32 (aref ops (+ pc 1))))))
            (go next))
        fail
          (when (= (incf failures) +vm-memo-after+)
            (setf memo (make-choice-memo regexp)))
          (if (backtrack)
              (go next)
              (return-from match (if best-registers (best) -1)))))))

(defmacro vm-body ()
  `(with-vm-state
     (with-vm-stack
       (with-vm-characters
         (with-vm-strings
           (with-vm-conditions
             (with-vm-results
               (vm-dispatch))))))))

;;; Entry points over SAP and UB8-VECTOR

(declaim (inline %match-in-sap-raw))
(defun %match-in-sap-raw (regexp sap start beg end stop registers)
  "Raw match entry: returns match-end >= 0, -1 on miss, or -(fail-pos + 3) <= -3
when JIT fail-skip identifies fail-pos past a leading disjoint [cs]+ run."
  (declare (type compiled-regexp regexp)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start beg end stop)
           (type fixnum-vector registers)
           (optimize (speed 3) (safety 0)))
  #+x86-64
  (let ((jit (re-jit-sap regexp)))
    (when jit
      (let ((res (sb-sys:with-pinned-objects (registers)
                   (%call-regex-jit jit sap start beg end stop
                                    (sb-sys:vector-sap registers)))))
        (declare (type fixnum res))
        (unless (= res -2)
          (when (>= res 0)
            (setf (aref registers 0) start
                  (aref registers 1) res))
          (return-from %match-in-sap-raw res)))))
  (vm-body))

(defun match-in-sap (regexp sap start beg end stop registers)
  "Match REGEXP at START in SAP[BEG..END) bounded by STOP.
Returns the exclusive match end position, or -1."
  (declare (type compiled-regexp regexp)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start beg end stop)
           (type fixnum-vector registers)
           (optimize (speed 3) (safety 0)))
  (let ((res (%match-in-sap-raw regexp sap start beg end stop registers)))
    (declare (type fixnum res))
    (if (>= res 0) res -1)))

(declaim (inline fastmap-has-p))
(defun fastmap-has-p (code lo hi others case-fold utf8)
  (declare (type fixnum code)
           (type (unsigned-byte 64) lo hi)
           (optimize (speed 3) (safety 0)))
  (when (and case-fold (>= code 128))
    (setf code (fold-code code t utf8)))
  (cond ((< code 64) (logbitp code lo))
        ((< code 128) (logbitp (- code 64) hi))
        (t others)))

(defconstant +required-least+ 256
  "The length of a search below which a required string is not looked for.")

(defun required-missing-p (regexp sap low stop)
  "True if the string every match of REGEXP has is not in SAP[LOW..STOP)."
  (declare (type compiled-regexp regexp)
           (type sb-sys:system-area-pointer sap)
           (type fixnum low stop))
  (let ((required (re-required regexp)))
    (and required
         (>= (- stop low) +required-least+)
         (let* ((literal (the ub8-vector (pf-lit required)))
                (to (- (1+ stop) (length literal))))
           (or (>= low to)
               (< (simd-find-literal-sap-forward
                   sap low to literal (pf-rare-a required)
                   (pf-rare-b required) (pf-case-fold required))
                  0))))))

(defun search-sap (regexp sap start limit beg end stop registers)
  "Search SAP for REGEXP starting at START up to LIMIT (inclusive/exclusive as
with regexp-search: FORWARD when START <= LIMIT). Returns match start or NIL."
  (declare (type compiled-regexp regexp)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start limit beg end stop)
           (type fixnum-vector registers)
           (optimize (speed 3) (safety 0)))
  (when (required-missing-p regexp sap (min start limit) stop)
    (return-from search-sap nil))
  (let* ((pf (re-prefilter regexp))
         (kind (pf-kind pf))
         (forward (<= start limit))
         (step (if forward 1 -1))
         ;; the start positions share one stack and one record of choices
         (*kept-stack* (list #()))
         (*kept-memo* (cons nil -1)))
    (declare (type fixnum step)
             (dynamic-extent *kept-stack* *kept-memo*))
    (if (not (eq kind :none))
        (loop for position of-type fixnum = start
                then (if (and forward (<= m -3))
                         (- -2 m)
                         (+ candidate step))
              for candidate of-type fixnum = (prefilter-candidate-sap
                                              regexp sap position limit beg end stop)
              for m of-type fixnum = -1
              do (when (< candidate 0)
                   (return nil))
                 (setf m (%match-in-sap-raw regexp sap candidate beg end stop registers))
                 (when (>= m 0)
                   (return candidate))
                 (when (if (and forward (<= m -3))
                           (> (- -2 m) limit)
                           (= candidate limit))
                   (return nil)))
        (let ((lo (re-fastmap-lo regexp))
              (hi (re-fastmap-hi regexp))
              (others (re-fastmap-non-ascii regexp))
              (case-fold (re-case-fold regexp))
              (utf8 (re-utf8 regexp))
              (anywhere (re-can-be-null regexp)))
          (declare (type (unsigned-byte 64) lo hi))
          (loop for position of-type fixnum = start then (+ position step)
                do (when (and (or anywhere
                                  (= position end)
                                  (let ((b (sb-sys:sap-ref-8 sap position)))
                                    (if (or (not utf8) (< b 128))
                                        (fastmap-has-p b lo hi others case-fold utf8)
                                        (multiple-value-bind (cp next)
                                            (utf8-decode-sap sap position stop)
                                          (declare (ignore next))
                                          (fastmap-has-p cp lo hi others case-fold utf8)))))
                              (>= (match-in-sap regexp sap position beg end stop registers) 0))
                     (return position))
                   (when (= position limit)
                     (return nil)))))))

(defun make-regexp-registers (regexp)
  "Allocate a register vector sized for REGEXP's capture groups."
  (declare (type compiled-regexp regexp))
  (let ((groups (min (re-group-count regexp) +re-max-regnum+)))
    (make-array (* 2 (1+ groups)) :element-type 'fixnum :initial-element -1)))

(defun match-in-ub8 (regexp octets start beg end stop registers)
  "Pin OCTETS and call MATCH-IN-SAP."
  (declare (type compiled-regexp regexp)
           (type ub8-vector octets)
           (type fixnum start beg end stop)
           (type fixnum-vector registers))
  (sb-sys:with-pinned-objects (octets)
    (match-in-sap regexp (sb-sys:vector-sap octets) start beg end stop registers)))

(defun search-ub8 (regexp octets start limit beg end stop registers)
  "Pin OCTETS and call SEARCH-SAP."
  (declare (type compiled-regexp regexp)
           (type ub8-vector octets)
           (type fixnum start limit beg end stop)
           (type fixnum-vector registers))
  (sb-sys:with-pinned-objects (octets)
    (search-sap regexp (sb-sys:vector-sap octets) start limit beg end stop registers)))

;;; regex-vm.cl ends here

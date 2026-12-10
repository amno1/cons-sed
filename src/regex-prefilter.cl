;;; regex-prefilter.cl --- fastmap and SIMD prefilter selection for sed regexps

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

;; Computes the ASCII fastmap and selects the best SIMD prefilter for a
;; compiled regexp:
;;
;;   :literal    a fixed UTF-8/byte string at a constant offset from match start
;;   :teddy      short literal alternation (2..16 branches) using u8.64-shuffle
;;   :bol        match starts at start of line
;;   :byte*      1..4 ASCII first bytes
;;   :ascii-lut  up to 48 ASCII first bytes (nibble LUT)
;;   :none       no prefilter (fall back to fastmap scan)

;;; Code:

(in-package :sed.api)

(defconstant +re-ascii-lut-limit+ 48
  "The largest set of first characters for which an :ascii-lut prefilter is made.")

(defconstant +re-teddy-max-literals+ 16
  "Maximum number of alternation branches handled by the :teddy prefilter.")

(defparameter *re-common-characters* " etaoinshrdlcumwfgypbvk
,.-_(){}[]\"'/:;="
  "ASCII characters ordered roughly from most to least common.")

(declaim (inline character-frequency))
(defun character-frequency (code)
  "Return how common byte CODE is; higher is more common, 0 is rare."
  (let ((rank (and (< code 128)
                   (position (code-char code) *re-common-characters*))))
    (if rank (- 100 rank) 0)))

(defun rarest-two (bytes)
  "Return the indices of the two least common bytes of BYTES (list or UB8-VECTOR)."
  (let ((index -1)
        (first -1)
        (first-frequency most-positive-fixnum)
        (second -1)
        (second-frequency most-positive-fixnum))
    (declare (type fixnum index first first-frequency second second-frequency))
    (flet ((consider (item)
             (let ((frequency (character-frequency
                               (if (characterp item) (char-code item) item))))
               (incf index)
               (cond ((< frequency first-frequency)
                      (shiftf second first index)
                      (shiftf second-frequency first-frequency frequency))
                     ((< frequency second-frequency)
                      (setf second index
                            second-frequency frequency))))))
      (declare (dynamic-extent #'consider))
      (map nil #'consider bytes))
    (values first (if (< second 0) first second))))

;;; Flattening & literal extraction

(declaim (inline alternative-p char-item-p item-width))
(defun alternative-p (node)
  (eq (first node) :alt))

(defun flatten-node (node)
  (case (first node)
    (:seq (mapcan #'flatten-node (rest node)))
    (:group (if (alternative-p (third node))
                (list node)
                (flatten-node (third node))))
    (t (list node))))

(defun ast-flat-items (ast)
  (unless (alternative-p ast)
    (flatten-node ast)))

(defun item-width (node &optional (utf8 t))
  "Fixed byte width of NODE when constant, or NIL."
  (case (first node)
    (:char (if (or (not utf8) (< (the fixnum (second node)) 128)) 1 nil))
    ((:any :set :syntax :not-syntax) (if utf8 nil 1))
    ((:assert :empty) 0)
    (t nil)))

(defun char-item-p (item)
  (eq (first item) :char))

(defun literal-prefilter (items case-fold utf8)
  "Return (BYTES-VECTOR . BYTE-OFFSET) for the longest fixed string in ITEMS
at a known byte offset, or NIL."
  (let ((offset 0)
        (best nil)
        (best-length 1)
        (best-offset 0))
    (loop while items
          do (cond ((char-item-p (first items))
                    (let* ((codes (loop while (and items (char-item-p (first items)))
                                        collect (second (pop items))))
                           (vec (make-literal codes case-fold utf8))
                           (vlen (length vec)))
                      (when (> vlen best-length)
                        (setf best vec
                              best-length vlen
                              best-offset offset))
                      (incf offset vlen)))
                   ((item-width (first items) utf8)
                    (incf offset (item-width (pop items) utf8)))
                   (t
                    (return))))
    (when best
      (cons best best-offset))))

;;; A string that every match has

(defun required-codes (items)
  "Return the codes of the longest fixed string in ITEMS, or nil.

ITEMS are the nodes that the pattern matches in sequence."
  (let ((best '()))
    (loop while items
          do (if (char-item-p (first items))
                 (let ((codes (loop while (and items (char-item-p (first items)))
                                    collect (second (pop items)))))
                   (when (> (length codes) (length best))
                     (setf best codes)))
                 (pop items)))
    best))

;;; Teddy multi-literal prefilter for :alt

(defun unwrap-top-alt (ast)
  "If AST (possibly wrapped in a capturing group) is an :alt node, return its branches."
  (loop while (eq (first ast) :group)
        do (setf ast (third ast)))
  (when (eq (first ast) :alt)
    (rest ast)))

(defun branch-leading-literal (branch case-fold utf8)
  "Extract the leading UB8-VECTOR literal of BRANCH if non-empty, else NIL."
  (let* ((items (flatten-node branch))
         (codes (loop while (and items (char-item-p (first items)))
                      collect (second (pop items)))))
    (when codes
      (let ((vec (make-literal codes case-fold utf8)))
        (when (plusp (length vec))
          vec)))))

(defun teddy-fill-pos-tables (literals pos case-fold)
  "Build widened 128-byte nibble table for byte POS across LITERALS."
  (let ((lo (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
        (hi (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for lit across literals
          for idx of-type fixnum from 0
          for bit of-type (unsigned-byte 8) = (ash 1 (logand idx 7))
          for b of-type (unsigned-byte 8) = (aref (the ub8-vector lit) pos)
          do (flet ((add-byte (byte)
                      (setf (aref lo (logand byte 15))
                            (logior (aref lo (logand byte 15)) bit)
                            (aref hi (ash byte -4))
                            (logior (aref hi (ash byte -4)) bit))))
               (add-byte b)
               (when (and case-fold (<= 97 b 122))
                 (add-byte (- b 32)))))
    (widen-nibble-luts lo hi)))

(defun teddy-prefilter (ast case-fold utf8)
  "Build a :teddy prefilter for literal alternations when applicable, else NIL."
  (let ((branches (unwrap-top-alt ast)))
    (when (and branches (<= 2 (length branches) +re-teddy-max-literals+))
      (let ((lits (mapcar (lambda (b) (branch-leading-literal b case-fold utf8))
                          branches)))
        (when (and (every #'identity lits)
                   ;; Case-folded non-ASCII literals fall back to normal matching.
                   (or (not case-fold)
                       (every (lambda (v)
                                (every (lambda (b) (< b 128))
                                       (the ub8-vector v)))
                              lits)))
          (let* ((vec (coerce lits 'simple-vector))
                 (min-len (reduce #'min vec :key (lambda (v) (length (the ub8-vector v)))))
                 (wide0 (teddy-fill-pos-tables vec 0 case-fold))
                 (wide1 (when (>= min-len 2)
                          (teddy-fill-pos-tables vec 1 case-fold))))
            (make-re-prefilter :kind :teddy
                               :offset 0
                               :lit vec
                               :teddy-wide0 wide0
                               :teddy-wide1 wide1
                               :teddy-min-len min-len
                               :case-fold case-fold)))))))

;;; First-character fastmap analysis (static, zero syntax-table dependency)

(defconstant +all-ascii-bits+ (1- (ash 1 128)))

(declaim (inline code-bits))
(defun code-bits (codes)
  (let ((set 0))
    (dolist (code codes set)
      (setf set (logior set (ash 1 code))))))

(defun charset-matches-ascii-p (charset code case-fold utf8)
  (let ((folded (fold-code code case-fold utf8))
        (mask (cs-class-mask charset)))
    (or (charset-ascii-bit-p charset folded)
        (and (not (zerop mask))
             (loop for class from 0 to 16
                   thereis (and (logbitp class mask)
                                (or (char-class-p code class utf8)
                                    (and case-fold
                                         (char-class-p folded class utf8)))))))))

(defun charset-first-set (charset case-fold utf8)
  (let ((set 0)
        (mask (cs-class-mask charset))
        (negated (cs-negated charset)))
    (loop for code below 128
          for held = (charset-matches-ascii-p charset code case-fold utf8)
          when (if negated (not held) held)
            do (setf set (logior set (ash 1 code))))
    (values set
            (or negated
                (plusp (length (cs-ranges charset)))
                (and utf8 (/= mask 0)))
            nil)))

(defun char-first-set (code case-fold utf8)
  (let ((folded (fold-code code case-fold utf8)))
    (cond (case-fold
           (let ((ascii (unfold-ascii-codes folded)))
             (values (code-bits ascii)
                     (or (>= code 128) (>= folded 128))
                     nil)))
          ((>= folded 128)
           (values 0 t nil))
          (t
           (values (code-bits (list folded)) nil nil)))))

(defun syntax-first-set (class negated utf8)
  (let ((set 0))
    (loop for code below 128
          for of-class = (if (= class +sword+)
                             (word-code-p code utf8)
                             (space-code-p code utf8))
          when (if negated (not of-class) of-class)
            do (setf set (logior set (ash 1 code))))
    (values set (or utf8 negated) nil)))

(defun seq-first-set (nodes case-fold utf8)
  (let ((set 0)
        (others nil))
    (dolist (node nodes (values set others t))
      (multiple-value-bind (node-set node-others node-null)
          (first-set node case-fold utf8)
        (setf set (logior set node-set)
              others (or others node-others))
        (unless node-null
          (return (values set others nil)))))))

(defun alt-first-set (nodes case-fold utf8)
  (let ((set 0)
        (others nil)
        (nullable nil))
    (dolist (node nodes (values set others nullable))
      (multiple-value-bind (node-set node-others node-null)
          (first-set node case-fold utf8)
        (setf set (logior set node-set)
              others (or others node-others)
              nullable (or nullable node-null))))))

(defun first-set (node case-fold utf8)
  (ecase (first node)
    (:char (char-first-set (second node) case-fold utf8))
    (:any (values +all-ascii-bits+ t nil))
    (:set (charset-first-set (second node) case-fold utf8))
    (:syntax (syntax-first-set (second node) nil utf8))
    (:not-syntax (syntax-first-set (second node) t utf8))
    ((:assert :empty) (values 0 nil t))
    (:backref (values +all-ascii-bits+ t t))
    (:group (first-set (third node) case-fold utf8))
    (:seq (seq-first-set (rest node) case-fold utf8))
    (:alt (alt-first-set (rest node) case-fold utf8))
    (:repeat
     (multiple-value-bind (set others nullable)
         (first-set (second node) case-fold utf8)
       (values set others (or nullable (zerop (third node))))))))

;;; Prefilter selection

(declaim (inline starts-line-p))
(defun starts-line-p (items)
  (let ((item (first items)))
    (and (eq (first item) :assert)
         (eq (second item) :bol))))

(defun literal-kind-prefilter (literal case-fold)
  (destructuring-bind (bytes . offset) literal
    (declare (type ub8-vector bytes))
    ;; If case-fold is enabled on non-ASCII literal, let fastmap/VM handle it.
    (when (and case-fold (some (lambda (b) (>= b 128)) bytes))
      (return-from literal-kind-prefilter nil))
    (multiple-value-bind (rare-a rare-b) (rarest-two bytes)
      (make-re-prefilter :kind :literal
                         :offset offset
                         :lit bytes
                         :rare-a rare-a
                         :rare-b rare-b
                         :case-fold case-fold))))

(defun set-prefilter (set others case-fold)
  (flet ((made (&rest arguments)
           (apply #'make-re-prefilter :case-fold case-fold arguments)))
    (let ((count (logcount set)))
      (cond (others
             (made :kind :none))
            ((<= 1 count 4)
             (made :kind (case count (1 :byte) (2 :bytes2) (t :bytes4))
                   :lit (coerce (loop for code below 128
                                      when (logbitp code set)
                                        collect code)
                                'ub8-vector)))
            ((<= count +re-ascii-lut-limit+)
             (multiple-value-bind (low high) (build-nibble-luts set)
               (made :kind :ascii-lut :lut-lo low :lut-hi high
                     :lut-wide (widen-nibble-luts low high))))
            (t
             (made :kind :none))))))

(defun %charset-equivalent-p (a b)
  (declare (type re-charset a b))
  (or (eq a b)
      (and (= (cs-lo a) (cs-lo b))
           (= (cs-hi a) (cs-hi b))
           (= (cs-class-mask a) (cs-class-mask b))
           (eq (cs-negated a) (cs-negated b))
           (equalp (cs-ranges a) (cs-ranges b)))))

(defun %ascii-only-charset-p (cs utf8)
  "True if CS's membership is fully captured by its 128-bit ASCII mask."
  (declare (type re-charset cs))
  (and (zerop (length (cs-ranges cs)))
       (or (not utf8)
           ;; :xdigit (11) and :ascii (12) are ASCII-only even in UTF-8.
           (zerop (logandc2 (cs-class-mask cs)
                            (logior (ash 1 11) (ash 1 12)))))))

(defun %fold-ascii-bits (bits case-fold)
  (if (not case-fold)
      bits
      (let ((out bits))
        (dotimes (code 128 out)
          (when (logbitp code bits)
            (dolist (twin (unfold-ascii-codes (fold-code code t nil)))
              (setf out (logior out (ash 1 twin)))))))))

(defun lead-cs-literal-prefilter (items case-fold utf8 delim)
  "Detect top-level [cs]+ followed immediately by a literal whose first byte is
disjoint from CS (e.g. [a-z]+=[0-9]+). Returns a :lead-cs-literal prefilter or NIL."
  (let ((cs nil)
        (lead-min 0)
        (rest nil))
    (cond
      ;; ERE [cs]+ or [cs]{k,} (min >= 1, unbounded max)
      ((and (consp items)
            (consp (first items))
            (eq (first (first items)) :repeat)
            (consp (second (first items)))
            (eq (first (second (first items))) :set)
            (>= (third (first items)) 1)
            (< (fourth (first items)) 0))
       (setf cs (second (second (first items)))
             lead-min (third (first items))
             rest (rest items)))
      ;; BRE [cs][cs]*
      ((and (consp items) (consp (cdr items))
            (eq (first (first items)) :set)
            (eq (first (second items)) :repeat)
            (consp (second (second items)))
            (eq (first (second (second items))) :set)
            (zerop (third (second items)))
            (< (fourth (second items)) 0)
            (%charset-equivalent-p (second (first items))
                                   (second (second (second items)))))
       (setf cs (second (first items))
             lead-min 1
             rest (cddr items))))
    (when (and cs rest (char-item-p (first rest))
               (not (cs-negated cs))
               (%ascii-only-charset-p cs utf8))
      (let* ((codes (loop while (and rest (char-item-p (first rest)))
                          collect (second (pop rest))))
             (vec (make-literal codes case-fold utf8)))
        (when (and (plusp (length vec))
                   (not (and case-fold (some (lambda (b) (>= b 128)) vec))))
          (let* ((raw-bits (logior (cs-lo cs) (ash (cs-hi cs) 64)))
                 (bits (%fold-ascii-bits raw-bits case-fold))
                 (b0 (aref vec 0)))
            (when (and (plusp bits)
                       (not (logbitp delim bits))
                       (or (>= b0 128) (not (logbitp b0 bits))))
              (multiple-value-bind (rare-a rare-b) (rarest-two vec)
                (make-re-prefilter :kind :lead-cs-literal
                                   :offset 0
                                   :lit vec
                                   :rare-a rare-a
                                   :rare-b rare-b
                                   :lead-lo (ldb (byte 64 0) bits)
                                   :lead-hi (ldb (byte 64 64) bits)
                                   :lead-min lead-min
                                   :case-fold case-fold)))))))))

(defun make-prefilter (regexp set others nullable)
  (let* ((case-fold (re-case-fold regexp))
         (utf8 (re-utf8 regexp))
         (delim (re-line-delim regexp))
         (ast (re-ast regexp))
         (items (ast-flat-items ast))
         (usable (not nullable))
         (literal (and usable items (literal-prefilter items case-fold utf8)))
         (lit-pf (and literal (literal-kind-prefilter literal case-fold)))
         (lead-cs-pf (and usable (not lit-pf) items
                          (lead-cs-literal-prefilter items case-fold utf8 delim))))
    (cond ((not usable)
           (make-re-prefilter :kind :none :case-fold case-fold))
          (lit-pf
           lit-pf)
          (lead-cs-pf
           lead-cs-pf)
          ((and items (starts-line-p items))
           (make-re-prefilter :kind :bol :case-fold case-fold))
          ((teddy-prefilter ast case-fold utf8))
          (t
           (set-prefilter set others case-fold)))))

(declaim (inline set-fastmap))
(defun set-fastmap (regexp set others nullable)
  (setf (re-fastmap-lo regexp) (ldb (byte 64 0) set)
        (re-fastmap-hi regexp) (ldb (byte 64 64) set)
        (re-fastmap-non-ascii regexp) (and others t)
        (re-can-be-null regexp) (and nullable t)))

(defun required-prefilter (regexp)
  "Return a prefilter for a string that every match of REGEXP has, or nil.

It is nil also where the prefilter of REGEXP already looks for a string."
  (unless (member (pf-kind (re-prefilter regexp))
                  '(:literal :teddy :lead-cs-literal))
    (let ((codes (required-codes (ast-flat-items (re-ast regexp))))
          (case-fold (re-case-fold regexp)))
      (and codes
           (literal-kind-prefilter
            (cons (make-literal codes case-fold (re-utf8 regexp)) 0)
            case-fold)))))

(defun analyze-regexp (regexp)
  "Compute the fastmap and SIMD prefilter for REGEXP."
  (multiple-value-bind (set others nullable)
      (first-set (re-ast regexp) (re-case-fold regexp) (re-utf8 regexp))
    (set-fastmap regexp set others nullable)
    (setf (re-prefilter regexp) (make-prefilter regexp set others nullable)
          (re-required regexp) (required-prefilter regexp))
    regexp))

;;; Direct ASCII [charset]+ run descriptor (VM bypass for subst.cl)

(defstruct (charset-run (:conc-name cr-) (:copier nil))
  ;; :range, :range2, :pos-lut, :neg-bytes2, :neg-range, :neg-lut, or :utf8-syntax
  (kind :pos-lut :type keyword)
  (lo0 0 :type (unsigned-byte 8))
  (span0 0 :type (unsigned-byte 8))
  (lo1 0 :type (unsigned-byte 8))
  (span1 0 :type (unsigned-byte 8))
  (b0 0 :type (unsigned-byte 8))
  (b1 0 :type (unsigned-byte 8))
  (delim 10 :type (unsigned-byte 8))
  (lut-wide nil :type (or null (simple-array (unsigned-byte 8) (128))))
  ;; Non-NIL for UTF-8 \w+, \W+, \s+, \S+: :word, :not-word, :space, :not-space
  (utf8-syntax nil :type (member nil :word :not-word :space :not-space))
  (ascii-lo 0 :type (unsigned-byte 64))
  (ascii-hi 0 :type (unsigned-byte 64)))

(defun %build-utf8-syntax-run (regexp line-delim)
  "Detect UTF-8 \\w+, \\W+, \\s+, \\S+ (zero groups) and build a hybrid
AVX-512 ASCII + UTF-8 codepoint CHARSET-RUN descriptor."
  (declare (type compiled-regexp regexp)
           (type (unsigned-byte 8) line-delim))
  (let ((ops (re-ops regexp)))
    (when (and (re-utf8 regexp)
               (zerop (re-group-count regexp))
               (= (length ops) 3)
               (= (re-word-op (aref ops 2)) +re-succeed+))
      (let* ((w0 (aref ops 0))
             (w1 (aref ops 1))
             (op0 (re-word-op w0))
             (op1 (re-word-op w1))
             (a0 (re-word-operand w0))
             (a1 (re-word-operand w1)))
        (when (and (= a0 a1)
                   (or (and (= op0 +re-syntaxspec+) (= op1 +re-skip-syntax+))
                       (and (= op0 +re-notsyntaxspec+) (= op1 +re-skip-notsyntax+))))
          (let* ((neg (= op0 +re-notsyntaxspec+))
                 (word-p (= a0 +sword+))
                 (mode (if word-p
                           (if neg :not-word :word)
                           (if neg :not-space :space)))
                 (bits 0))
            (dotimes (code 128)
              (let ((in-class (if word-p
                                  (word-code-p code nil)
                                  (space-code-p code nil))))
                (when (if neg (not in-class) in-class)
                  (setf bits (logior bits (ash 1 code))))))
            ;; Never consume LINE-DELIM across record boundaries.
            (setf bits (logandc2 bits (ash 1 line-delim)))
            (multiple-value-bind (low high) (build-nibble-luts bits)
              (make-charset-run :kind :utf8-syntax
                                :delim line-delim
                                :lut-wide (widen-nibble-luts low high)
                                :utf8-syntax mode
                                :ascii-lo (ldb (byte 64 0) bits)
                                :ascii-hi (ldb (byte 64 64) bits)))))))))

(defun extract-charset-run-spec (regexp)
  "If REGEXP is a pure ASCII-classifiable [charset]+ run with 0 capture groups,
return (VALUES ASCII-BITS NEGATED-P), else (VALUES NIL NIL)."
  (declare (type compiled-regexp regexp))
  (let ((ops (re-ops regexp))
        (consts (re-consts regexp))
        (utf8 (re-utf8 regexp))
        (case-fold (re-case-fold regexp)))
    (unless (and (zerop (re-group-count regexp))
                 (= (length ops) 3)
                 (= (re-word-op (aref ops 2)) +re-succeed+))
      (return-from extract-charset-run-spec (values nil nil)))
    (let* ((w0 (aref ops 0))
           (w1 (aref ops 1))
           (op0 (re-word-op w0))
           (op1 (re-word-op w1))
           (a0 (re-word-operand w0))
           (a1 (re-word-operand w1)))
      (cond
        ;; [cs]+ (ERE / GNU BRE) or [cs][cs]* (POSIX BRE)
        ((and (= op0 +re-charset+) (= op1 +re-skip-charset+))
         (let ((cs0 (the re-charset (svref consts a0)))
               (cs1 (the re-charset (svref consts a1))))
           (when (and (%charset-equivalent-p cs0 cs1)
                      (%ascii-only-charset-p cs0 utf8))
             (let ((bits (logior (cs-lo cs0) (ash (cs-hi cs0) 64))))
               (values (%fold-ascii-bits bits case-fold) (cs-negated cs0))))))
        ;; Single ASCII byte repetition: a+, ` +`
        ((and (= op0 +re-exactn+) (= op1 +re-skip-charset+))
         (let ((lit (the ub8-vector (svref consts a0)))
               (cs1 (the re-charset (svref consts a1))))
           (when (and (= (length lit) 1)
                      (< (aref lit 0) 128)
                      (not (cs-negated cs1))
                      (zerop (length (cs-ranges cs1)))
                      (zerop (cs-class-mask cs1))
                      (= (logior (cs-lo cs1) (ash (cs-hi cs1) 64))
                         (ash 1 (aref lit 0))))
             (values (%fold-ascii-bits (ash 1 (aref lit 0)) case-fold) nil))))
        ;; C-locale \w+, \W+, \s+, \S+
        ((and (not utf8)
              (= a0 a1)
              (or (and (= op0 +re-syntaxspec+) (= op1 +re-skip-syntax+))
                  (and (= op0 +re-notsyntaxspec+) (= op1 +re-skip-notsyntax+))))
         (let ((bits 0)
               (neg (= op0 +re-notsyntaxspec+)))
           (dotimes (code 128)
             (when (if (= a0 +sword+)
                       (word-code-p code nil)
                       (space-code-p code nil))
               (setf bits (logior bits (ash 1 code)))))
           (values bits neg)))
        (t
         (values nil nil))))))

(defun %single-ascii-range (bits)
  "If BITS is a single non-empty contiguous range [LO..HI], return (VALUES LO SPAN)."
  (when (plusp bits)
    (let* ((lo (1- (integer-length (logand bits (- bits)))))
           (hi (1- (integer-length bits)))
           (span (- hi lo)))
      (when (= (logcount bits) (1+ span))
        (values lo span)))))

(defun %two-ascii-ranges (bits)
  "If BITS is two disjoint contiguous ASCII ranges, return (VALUES LO0 SPAN0 LO1 SPAN1)."
  (when (plusp bits)
    (let* ((lo0 (1- (integer-length (logand bits (- bits)))))
           (hi0 (loop for k from lo0 below 128
                      while (logbitp k bits)
                      finally (return (1- k))))
           (span0 (- hi0 lo0))
           (mask0 (ash (1- (ash 1 (1+ span0))) lo0))
           (rem (logandc2 bits mask0)))
      (multiple-value-bind (lo1 span1) (%single-ascii-range rem)
        (when lo1
          (values lo0 span0 lo1 span1))))))

(defun build-charset-run (regexp line-delim)
  "Return a CHARSET-RUN descriptor for REGEXP under LINE-DELIM, or NIL."
  (declare (type compiled-regexp regexp)
           (type (unsigned-byte 8) line-delim))
  (multiple-value-bind (bits negated-p) (extract-charset-run-spec regexp)
    (unless bits
      (return-from build-charset-run (%build-utf8-syntax-run regexp line-delim)))
    (if (not negated-p)
        (let ((match-bits (logandc2 bits (ash 1 line-delim))))
          (when (zerop match-bits)
            (return-from build-charset-run nil))
          (multiple-value-bind (lo0 span0) (%single-ascii-range match-bits)
            (when lo0
              (return-from build-charset-run
                (make-charset-run :kind :range :lo0 lo0 :span0 span0
                                  :delim line-delim))))
          (multiple-value-bind (lo0 span0 lo1 span1) (%two-ascii-ranges match-bits)
            (when lo0
              (return-from build-charset-run
                (make-charset-run :kind :range2
                                  :lo0 lo0 :span0 span0 :lo1 lo1 :span1 span1
                                  :delim line-delim))))
          (multiple-value-bind (low high) (build-nibble-luts match-bits)
            (make-charset-run :kind :pos-lut
                              :delim line-delim
                              :lut-wide (widen-nibble-luts low high))))
        ;; Negated ASCII-only set: stop bytes are BITS U {LINE-DELIM}.
        (let* ((stop-bits (logior bits (ash 1 line-delim)))
               (cnt (logcount stop-bits)))
          (when (<= cnt 2)
            (let* ((b0 (1- (integer-length (logand stop-bits (- stop-bits)))))
                   (rem (logandc2 stop-bits (ash 1 b0)))
                   (b1 (if (plusp rem)
                           (1- (integer-length (logand rem (- rem))))
                           b0)))
              (return-from build-charset-run
                (make-charset-run :kind :neg-bytes2 :b0 b0 :b1 b1 :delim line-delim))))
          (let ((other-bits (logandc2 bits (ash 1 line-delim))))
            (multiple-value-bind (lo0 span0) (%single-ascii-range other-bits)
              (when lo0
                (return-from build-charset-run
                  (make-charset-run :kind :neg-range
                                    :lo0 lo0 :span0 span0 :delim line-delim)))))
          (multiple-value-bind (low high) (build-nibble-luts stop-bits)
            (make-charset-run :kind :neg-lut
                              :delim line-delim
                              :lut-wide (widen-nibble-luts low high)))))))

(defun %build-syntax-stop-lut (pred)
  (let ((stop-bits 0))
    (dotimes (code 128)
      (unless (funcall pred code nil)
        (setf stop-bits (logior stop-bits (ash 1 code)))))
    (multiple-value-bind (lo hi) (build-nibble-luts stop-bits)
      (widen-nibble-luts lo hi))))

(eval-when (:load-toplevel :execute)
  (setf *word-stop-lut-wide*     (%build-syntax-stop-lut #'word-code-p)
        *notword-stop-lut-wide*  (%build-syntax-stop-lut (lambda (c u) (not (word-code-p c u))))
        *space-stop-lut-wide*    (%build-syntax-stop-lut #'space-code-p)
        *notspace-stop-lut-wide* (%build-syntax-stop-lut (lambda (c u) (not (space-code-p c u))))))

;;; Direct EOL-anchored [cs]*<lit>$ / <lit>$ descriptor (VM/JIT bypass for subst.cl)

(defstruct (eol-suffix (:conc-name es-) (:copier nil))
  (lit (make-array 0 :element-type '(unsigned-byte 8)) :type ub8-vector)
  (case-fold nil :type boolean)
  (has-prefix nil :type boolean)
  (cs-lo 0 :type (unsigned-byte 64))
  (cs-hi 0 :type (unsigned-byte 64))
  (min-prefix 0 :type fixnum)
  (delim 10 :type (unsigned-byte 8)))

(defun %extract-eol-prefix-bits (node case-fold utf8 delim)
  "Return ASCII 128-bit mask for positive ASCII-only prefix item NODE, or NIL."
  (let ((raw-bits
          (case (first node)
            (:set
             (let ((cs (second node)))
               (when (and (not (cs-negated cs)) (%ascii-only-charset-p cs utf8))
                 (logior (cs-lo cs) (ash (cs-hi cs) 64)))))
            (:char
             (let ((code (the fixnum (second node))))
               (when (< code 128)
                 (ash 1 code))))
            (:syntax
             (when (not utf8)
               (let ((bits 0) (cls (second node)))
                 (dotimes (c 128 bits)
                   (when (if (= cls +sword+) (word-code-p c nil) (space-code-p c nil))
                     (setf bits (logior bits (ash 1 c))))))))
            (t nil))))
    (when raw-bits
      (let ((folded (%fold-ascii-bits raw-bits case-fold)))
        (when (and (plusp folded) (not (logbitp delim folded)))
          folded)))))

(defun build-eol-suffix (regexp line-delim)
  "Recognize 0-group single-line EOL-anchored patterns: $, <lit>$, [cs]*<lit>$,
[cs]+<lit>$, [cs][cs]*<lit>$, [cs]+$, [cs]*$. Returns EOL-SUFFIX or NIL."
  (declare (type compiled-regexp regexp)
           (type (unsigned-byte 8) line-delim))
  (when (or (plusp (re-group-count regexp))
            (re-multiline regexp))
    (return-from build-eol-suffix nil))
  (let ((items (ast-flat-items (re-ast regexp))))
    (unless items
      (return-from build-eol-suffix nil))
    (let* ((rev (reverse items))
           (tail (first rev)))
      (unless (and (consp tail)
                   (eq (first tail) :assert)
                   (member (second tail) '(:eol :eos)))
        (return-from build-eol-suffix nil))
      (setf rev (rest rev))
      (let ((lit-codes nil))
        (loop while (and rev (char-item-p (first rev)))
              do (push (second (pop rev)) lit-codes))
        (let* ((case-fold (re-case-fold regexp))
               (utf8 (re-utf8 regexp))
               (lit (if lit-codes
                        (make-literal lit-codes case-fold utf8)
                        (make-array 0 :element-type '(unsigned-byte 8))))
               (prefix (nreverse rev)))
          (when (or (find line-delim lit)
                    (and case-fold (some (lambda (b) (>= b 128)) lit)))
            (return-from build-eol-suffix nil))
          (cond
            ((null prefix)
             (make-eol-suffix :lit lit :case-fold case-fold
                              :has-prefix nil :delim line-delim))
            ;; ERE/BRE [cs]*, [cs]+, [cs]{m,}
            ((and (null (rest prefix))
                  (eq (first (first prefix)) :repeat)
                  (>= (third (first prefix)) 0)
                  (< (fourth (first prefix)) 0))
             (let ((bits (%extract-eol-prefix-bits (second (first prefix))
                                                   case-fold utf8 line-delim)))
               (when bits
                 (make-eol-suffix :lit lit
                                  :case-fold case-fold
                                  :has-prefix t
                                  :cs-lo (ldb (byte 64 0) bits)
                                  :cs-hi (ldb (byte 64 64) bits)
                                  :min-prefix (third (first prefix))
                                  :delim line-delim))))
            ;; BRE [cs][cs]*
            ((and (= (length prefix) 2)
                  (eq (first (first prefix)) :set)
                  (eq (first (second prefix)) :repeat)
                  (consp (second (second prefix)))
                  (eq (first (second (second prefix))) :set)
                  (zerop (third (second prefix)))
                  (< (fourth (second prefix)) 0)
                  (%charset-equivalent-p (second (first prefix))
                                         (second (second (second prefix)))))
             (let ((bits (%extract-eol-prefix-bits (first prefix)
                                                   case-fold utf8 line-delim)))
               (when bits
                 (make-eol-suffix :lit lit
                                  :case-fold case-fold
                                  :has-prefix t
                                  :cs-lo (ldb (byte 64 0) bits)
                                  :cs-hi (ldb (byte 64 64) bits)
                                  :min-prefix 1
                                  :delim line-delim))))
            (t nil)))))))

;;; regex-prefilter.cl ends here

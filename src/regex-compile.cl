;;; regex-compile.cl --- compile sed regexp AST to bytecode and skip loops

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

;; Compiles a parsed regexp AST into 32-bit VM instructions, collapsing
;; mutually-exclusive greedy single-item loops into non-backtracking `skip-*'
;; instructions and precomputing SIMD skip tables on charsets.

;;; Code:

(in-package :sed.api)

(declaim (inline insn))
(defstruct (insn (:conc-name insn-)
                 (:constructor make-insn (op &optional (a 0) (b 0) (c 0) target))
                 (:copier nil))
  op
  (a 0)
  (b 0)
  (c 0)
  target)

(declaim (inline re-label))
(defstruct (re-label (:conc-name label-)
                     (:constructor make-label ())
                     (:copier nil))
  (pos nil))

(declaim (inline insn-size))
(defun insn-size (insn)
  (1+ (svref *re-opcode-extras* (insn-op insn))))

;;; AST properties

(defun ast-nullable-p (node)
  "Return true if the syntax tree NODE can match the empty string."
  (ecase (first node)
    ((:char :any :set :syntax :not-syntax) nil)
    ((:assert :backref :empty) t)
    (:group (ast-nullable-p (third node)))
    (:seq (every #'ast-nullable-p (rest node)))
    (:alt (some #'ast-nullable-p (rest node)))
    (:repeat (or (zerop (third node)) (ast-nullable-p (second node))))))

(declaim (inline simple-node-p))
(defun simple-node-p (node &optional (utf8 t))
  "Return true if NODE matches exactly one single-byte/simple character instruction."
  (case (first node)
    (:char (or (not utf8) (< (the fixnum (second node)) 128)))
    ((:any :set :syntax :not-syntax) t)
    (:seq (and (= (length (rest node)) 1) (simple-node-p (second node) utf8)))
    (t nil)))

;;; Nibble LUT helpers (shared with regex-prefilter.cl and regex-simd.cl)

(defun build-nibble-luts (set)
  "Return two 16-byte tables (LOW HIGH) testing membership of ASCII bytes in SET."
  (let ((low (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
        (high (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (nibble 8)
      (setf (aref high nibble) (ash 1 nibble)))
    (dotimes (code 128)
      (when (logbitp code set)
        (setf (aref low (logand code 15))
              (logior (aref low (logand code 15)) (ash 1 (ash code -4))))))
    (values low high)))

(defun widen-nibble-luts (low high)
  "Combine 16-byte LOW and HIGH into a 128-byte kernel table (LOW x4, HIGH x4)."
  (let ((wide (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i 64 wide)
      (setf (aref wide i) (aref low (logand i 15))
            (aref wide (+ 64 i)) (aref high (logand i 15))))))

;;; Charsets

(declaim (inline charset-ascii-bit-p))
(defun charset-ascii-bit-p (charset code)
  (if (< code 64)
      (logbitp code (cs-lo charset))
      (logbitp (- code 64) (cs-hi charset))))

(defun charset-in-ranges-p (charset code)
  (let ((ranges (cs-ranges charset)))
    (loop for i from 0 below (length ranges) by 2
          thereis (<= (aref ranges i) code (aref ranges (1+ i))))))

(defun charset-in-classes-p (mask code &optional (utf8-p t))
  (loop for class from 0 to 16
        thereis (and (logbitp class mask)
                     (char-class-p code class utf8-p))))

(defun charset-holds (charset code &optional (utf8-p t))
  "Return true if character CODE is listed in CHARSET, ignoring negation."
  (let ((mask (cs-class-mask charset)))
    (cond ((< code 128)
           (charset-ascii-bit-p charset code))
          ((charset-in-ranges-p charset code) t)
          ((not (zerop mask))
           (charset-in-classes-p mask code utf8-p))
          (t nil))))

(defun charset-member (charset code &optional (utf8-p t))
  "Return :YES or :NO for whether CHARSET matches CODE."
  (let ((held (charset-holds charset code utf8-p)))
    (if (if (cs-negated charset) (not held) held)
        :yes
        :no)))

(defun make-single-charset (code)
  "Return a charset that matches only character CODE."
  (let ((charset (make-re-charset)))
    (cond ((< code 64) (setf (cs-lo charset) (ash 1 code)))
          ((< code 128) (setf (cs-hi charset) (ash 1 (- code 64))))
          (t (setf (cs-ranges charset)
                   (make-array 2 :element-type 'fixnum
                                 :initial-contents (list code code)))))
    charset))

(defun charset-only-bits-p (charset)
  "Return true if CHARSET lists only ASCII characters and no non-ASCII ranges/classes."
  (and (zerop (length (cs-ranges charset)))
       (zerop (cs-class-mask charset))))

(declaim (inline charset-bits-disjoint-p charset-bits-within-p))
(defun charset-bits-disjoint-p (one other)
  (and (zerop (logand (cs-lo one) (cs-lo other)))
       (zerop (logand (cs-hi one) (cs-hi other)))))

(defun charset-bits-within-p (one other)
  "Return true if all ASCII characters of charset ONE are also in OTHER."
  (and (zerop (logandc2 (cs-lo one) (cs-lo other)))
       (zerop (logandc2 (cs-hi one) (cs-hi other)))))

(defun charsets-exclusive-p (body following)
  "Return true if two charsets are known to have no character in common."
  (let ((body-negated (cs-negated body))
        (following-negated (cs-negated following)))
    (cond ((and body-negated following-negated)
           nil)
          (following-negated
           (and (charset-only-bits-p body)
                (charset-bits-within-p body following)))
          ((not (charset-only-bits-p following))
           nil)
          (body-negated
           (charset-bits-within-p following body))
          (t
           (charset-bits-disjoint-p body following)))))

(defun prepare-charset-skip (charset case-fold utf8)
  "Precompute SIMD skip metadata on CHARSET when its stop condition is ASCII-only."
  (when (and (zerop (length (cs-ranges charset)))
             (or (not utf8) (zerop (cs-class-mask charset))))
    (let ((set (logior (cs-lo charset) (ash (cs-hi charset) 64))))
      (when case-fold
        (dotimes (code 128)
          (when (logbitp code set)
            (dolist (twin (unfold-ascii-codes (fold-code code t utf8)))
              (setf set (logior set (ash 1 twin)))))))
      (if (cs-negated charset)
          ;; Negated ASCII-only set: stop on any byte in SET (non-ASCII bytes >= 128 never stop).
          (let ((cnt (logcount set)))
            (cond
              ((= cnt 1)
               (let ((b (loop for k below 128 when (logbitp k set) return k)))
                 (setf (cs-skip-kind charset) :byte
                       (cs-skip-byte charset) b)))
              ((> cnt 1)
               (multiple-value-bind (low high) (build-nibble-luts set)
                 (setf (cs-skip-kind charset) :lut
                       (cs-skip-lut-wide charset) (widen-nibble-luts low high))))))
          ;; Positive ASCII-only set: stop on any ASCII byte NOT in SET, or any byte >= 128.
          (let ((inv (logxor set (1- (ash 1 128)))))
            (multiple-value-bind (low high) (build-nibble-luts inv)
              (setf (cs-skip-kind charset) :lut-or-nonascii
                    (cs-skip-lut-wide charset) (widen-nibble-luts low high)))))))
  charset)

;;; Literals

(defun fold-codes (codes case-fold &optional (utf8 t))
  "Return character CODES folded to lowercase when CASE-FOLD is true."
  (if case-fold
      (mapcar (lambda (code) (fold-code code t utf8)) codes)
      codes))

(defun make-literal (codes case-fold &optional (utf8 t))
  "Encode CODES into a UB8-VECTOR literal (UTF-8 when UTF8 is true)."
  (let ((translated (fold-codes codes case-fold utf8)))
    (codes-to-utf8-vector translated utf8)))

;;; Code walking for mutually-exclusive loop elimination

(declaim (inline failure-jump-op-p consuming-op-p condition-op-p
                 jump-back-op-p fork-op-p insn-target-pos op-at))
(defun failure-jump-op-p (op)
  (or (eql op +re-on-failure-jump+)
      (eql op +re-on-failure-jump-loop+)
      (eql op +re-on-failure-jump-nastyloop+)
      (eq op :smart)
      (eq op :ofks)))

(defun consuming-op-p (op)
  (or (eql op +re-succeed+) (eql op +re-exactn+) (eql op +re-charset+)
      (eql op +re-anychar+) (eql op +re-syntaxspec+) (eql op +re-notsyntaxspec+)))

(defun condition-op-p (op)
  (or (eql op +re-begbuf+) (eql op +re-wordbound+) (eql op +re-notwordbound+)
      (eql op +re-begline+) (eql op +re-endline+) (eql op +re-endbuf+)
      (eql op +re-wordbeg+) (eql op +re-wordend+)))

(defun jump-back-op-p (op)
  (or (eql op +re-jump+) (eql op +re-counter-next+)))

(defun fork-op-p (op)
  (or (failure-jump-op-p op) (eql op +re-counter-loop+)))

(defun insn-target-pos (insn)
  (label-pos (insn-target insn)))

(defun op-at (insns index)
  (insn-op (aref insns index)))

(defun follow-targets (insns function first second from loop-beg loop-end two-way)
  (when two-way
    (when (> first second)
      (rotatef first second))
    (when (or (<= second from)
              (not (walk-firstchars insns function second loop-beg loop-end)))
      (return-from follow-targets :fail)))
  (cond ((> first from) (values first loop-beg loop-end))
        ((< first loop-beg) :fail)
        ((= first loop-beg) :true)
        (t (values first first second))))

(defun step-jump (insns function p loop-beg loop-end)
  (let ((target (insn-target-pos (aref insns p))))
    (cond ((> target p)
           (values target loop-beg loop-end))
          ((fork-op-p (op-at insns target))
           (follow-targets insns function target (insn-target-pos (aref insns target))
                           p loop-beg loop-end t))
          (t
           (follow-targets insns function target loop-end p loop-beg loop-end nil)))))

(defun fork-other-way (insns p target)
  (let ((next (1+ p)))
    (if (and (failure-jump-op-p (op-at insns p))
             (< next (length insns))
             (eql (op-at insns next) +re-jump+))
        (let ((start (insn-target-pos (aref insns next))))
          (if (or (> start p) (> target p))
              start
              next))
        next)))

(defun step-fork (insns function p loop-beg loop-end)
  (let ((target (insn-target-pos (aref insns p))))
    (follow-targets insns function target (fork-other-way insns p target)
                    p loop-beg loop-end t)))

(defun after-counter-reset (insns p)
  (let ((reset (aref insns p))
        (next (and (< (1+ p) (length insns)) (aref insns (1+ p)))))
    (if (and next
             (eql (insn-op next) +re-counter-loop+)
             (= (insn-a next) (insn-a reset))
             (> (insn-b next) 0))
        (+ p 2)
        (1+ p))))

(defun walk-step (insns function p loop-beg loop-end)
  (let ((op (op-at insns p)))
    (cond ((consuming-op-p op)
           (if (funcall function p) :true :fail))
          ((condition-op-p op)
           (if (funcall function p)
               :true
               (values (1+ p) loop-beg loop-end)))
          ((eql op +re-duplicate+)
           (if (funcall function p)
               (values (1+ p) loop-beg loop-end)
               :fail))
          ((jump-back-op-p op)
           (step-jump insns function p loop-beg loop-end))
          ((fork-op-p op)
           (step-fork insns function p loop-beg loop-end))
          ((eql op +re-counter-reset+)
           (values (after-counter-reset insns p) loop-beg loop-end))
          ((or (eql op +re-no-op+)
               (eql op +re-start-memory+)
               (eql op +re-stop-memory+))
           (values (1+ p) loop-beg loop-end))
          (t
           (error "Impossible instruction in a regexp: ~S" op)))))

(defun walk-firstchars (insns function p loop-beg loop-end)
  (loop
    (cond ((= p (length insns)) (return nil))
          ((= p loop-end) (return t))
          ((> p loop-end) (return nil)))
    (multiple-value-bind (next next-beg next-end)
        (walk-step insns function p loop-beg loop-end)
      (case next
        (:true (return t))
        (:fail (return nil))
        (t (setf p next
                 loop-beg next-beg
                 loop-end next-end))))))

(defun forall-firstchar (insns start function)
  (walk-firstchars insns function start -1 (1+ (length insns))))

;;; Non-backtracking loop elimination

(defstruct (loop-body (:conc-name body-)
                      (:constructor make-loop-body (op a char set))
                      (:copier nil))
  op
  a
  char
  set
  (unconstrained t))

(defun describe-loop-body (insn consts)
  (let ((op (insn-op insn))
        (a (insn-a insn)))
    (make-loop-body op a
                    (and (eql op +re-exactn+)
                         (= (length (the ub8-vector (aref consts a))) 1)
                         (aref (the ub8-vector (aref consts a)) 0))
                    (and (eql op +re-charset+) (aref consts a)))))

(declaim (inline constrain syntax-body-p))
(defun constrain (body excluded)
  (unless excluded
    (setf (body-unconstrained body) nil))
  excluded)

(defun syntax-body-p (body op class)
  (and (eql (body-op body) op)
       (= (body-a body) class)))

(defun excludes-char-p (body code)
  (cond ((body-char body) (/= code (body-char body)))
        ((body-set body) (eq (charset-member (body-set body) code) :no))
        ((eql (body-op body) +re-anychar+) (= code 10))
        (t nil)))

(defun excludes-charset-p (body following)
  (cond ((body-char body) (eq (charset-member following (body-char body)) :no))
        ((body-set body) (charsets-exclusive-p (body-set body) following))
        (t nil)))

(defun excludes-word-edge-p (body op)
  (cond ((eql op +re-wordbeg+)
         (syntax-body-p body +re-notsyntaxspec+ +sword+))
        ((eql op +re-wordend+)
         (syntax-body-p body +re-syntaxspec+ +sword+))
        (t nil)))

(defun excludes-insn-p (body insn consts &optional multiline)
  (let ((op (insn-op insn))
        (a (insn-a insn)))
    (cond ((eql op +re-succeed+) (body-unconstrained body))
          ((eql op +re-exactn+)
           (let ((lit (the ub8-vector (aref consts a))))
             (and (plusp (length lit))
                  (< (aref lit 0) 128)
                  (excludes-char-p body (aref lit 0)))))
          ((eql op +re-charset+) (excludes-charset-p body (aref consts a)))
          ((eql op +re-syntaxspec+) (syntax-body-p body +re-notsyntaxspec+ a))
          ((eql op +re-notsyntaxspec+) (syntax-body-p body +re-syntaxspec+ a))
          ((eql op +re-endline+)
           (if multiline
               (constrain body (excludes-char-p body 10))
               t))
          ((eql op +re-endbuf+) t)
          ((or (eql op +re-wordbeg+) (eql op +re-wordend+))
           (constrain body (excludes-word-edge-p body op)))
          ((condition-op-p op) (constrain body nil))
          (t nil))))

(defun mutually-exclusive-p (insns body-index exit-pos consts &optional multiline)
  (let ((body (describe-loop-body (aref insns body-index) consts)))
    (forall-firstchar insns exit-pos
                      (lambda (index)
                        (excludes-insn-p body (aref insns index) consts multiline)))))

;;; Code emission

(defstruct (code-builder (:conc-name builder-)
                         (:constructor make-code-builder (case-fold utf8))
                         (:copier nil))
  (case-fold nil :type boolean)
  (utf8 t :type boolean)
  (insns (make-array 64 :adjustable t :fill-pointer 0))
  (consts (make-array 16 :adjustable t :fill-pointer 0))
  (counters 0 :type fixnum)
  (smart '()))

(declaim (inline emit emit-jump place-label place-here add-const))
(defun emit (builder op &optional (a 0) (b 0) (c 0) target)
  (vector-push-extend (make-insn op a b c target) (builder-insns builder)))

(defun emit-jump (builder op label)
  (emit builder op 0 0 0 label))

(defun place-label (builder label)
  (setf (label-pos label) (fill-pointer (builder-insns builder)))
  label)

(defun place-here (builder)
  (place-label builder (make-label)))

(defun add-const (builder object)
  (vector-push-extend object (builder-consts builder)))

(defun emit-literal (builder codes)
  (emit builder +re-exactn+
        (add-const builder (make-literal codes
                                         (builder-case-fold builder)
                                         (builder-utf8 builder)))))

(defun emit-seq (builder nodes)
  (loop while nodes
        do (if (eq (first (first nodes)) :char)
               (emit-literal builder
                             (loop while (and nodes (eq (first (first nodes)) :char))
                                   collect (second (pop nodes))))
               (emit-node builder (pop nodes)))))

(defun emit-alternatives (builder alternatives)
  (let ((exit (make-label)))
    (loop for (alternative . more) on alternatives
          do (if more
                 (let ((next (make-label)))
                   (emit-jump builder +re-on-failure-jump+ next)
                   (emit-node builder alternative)
                   (emit-jump builder +re-jump+ exit)
                   (place-label builder next))
                 (emit-node builder alternative)))
    (place-label builder exit)))

(defun emit-group (builder number body)
  (let ((kept (<= number +re-max-regnum+)))
    (when kept
      (emit builder +re-start-memory+ number))
    (emit-node builder body)
    (when kept
      (emit builder +re-stop-memory+ number))))

;;; Loops

(defun emit-optional (builder op body)
  (let ((exit (make-label)))
    (emit-jump builder op exit)
    (emit-node builder body)
    (place-label builder exit)))

(defun emit-star (builder op body)
  (let ((start (place-here builder))
        (exit (make-label)))
    (emit-jump builder op exit)
    (emit-node builder body)
    (emit-jump builder +re-jump+ start)
    (place-label builder exit)))

(defun emit-smart-star (builder body)
  (push (fill-pointer (builder-insns builder)) (builder-smart builder))
  (emit-star builder :smart body))

(defun emit-plus (builder op body)
  (let ((start (place-here builder))
        (exit (make-label)))
    (emit-node builder body)
    (emit-jump builder op exit)
    (emit-jump builder +re-jump+ start)
    (place-label builder exit)))

(defun emit-greedy-loop (builder body zero)
  (let* ((simple (simple-node-p body (builder-utf8 builder)))
         (op (if (or simple (not (ast-nullable-p body)))
                 +re-on-failure-jump+
                 +re-on-failure-jump-loop+)))
    (cond ((not simple)
           (if zero
               (emit-star builder op body)
               (emit-plus builder op body)))
          (t
           (unless zero
             (emit-node builder body))
           (emit-smart-star builder body)))))

(defun emit-simple-repeat (builder body zero many greedy)
  (declare (ignore greedy))
  (if many
      (emit-greedy-loop builder body zero)
      (emit-optional builder +re-on-failure-jump+ body)))

(defun emit-counted-loop (builder body minimum maximum)
  (let ((counter (builder-counters builder))
        (head (make-label))
        (exit (make-label)))
    (incf (builder-counters builder))
    (emit builder +re-counter-reset+ counter)
    (place-label builder head)
    (emit builder +re-counter-loop+ counter minimum maximum exit)
    (emit-node builder body)
    (emit builder +re-counter-next+ counter 0 0 head)
    (place-label builder exit)))

(defun emit-interval (builder body minimum maximum)
  (cond ((and (= minimum 0) (= maximum -1))
         (emit-star builder +re-on-failure-jump-loop+ body))
        ((and (= minimum 0) (= maximum 1))
         (emit-optional builder +re-on-failure-jump-loop+ body))
        (t
         (emit-counted-loop builder body minimum maximum))))

(defun emit-repeat (builder body minimum maximum greedy style)
  (ecase style
    (:simple (emit-simple-repeat builder body (= minimum 0) (= maximum -1) greedy))
    (:interval (emit-interval builder body minimum maximum))))

(defun assertion-op (kind)
  (ecase kind
    (:bol +re-begline+)
    (:eol +re-endline+)
    (:bos +re-begbuf+)
    (:eos +re-endbuf+)
    (:wordbound +re-wordbound+)
    (:notwordbound +re-notwordbound+)
    (:wordbeg +re-wordbeg+)
    (:wordend +re-wordend+)))

(defun emit-node (builder node)
  (ecase (first node)
    (:seq (emit-seq builder (rest node)))
    (:alt (emit-alternatives builder (rest node)))
    (:group (emit-group builder (second node) (third node)))
    (:repeat (apply #'emit-repeat builder (rest node)))
    (:empty nil)
    (:char (emit-literal builder (list (second node))))
    (:any (emit builder +re-anychar+))
    (:set
     (let ((cs (second node)))
       (prepare-charset-skip cs (builder-case-fold builder) (builder-utf8 builder))
       (emit builder +re-charset+ (add-const builder cs))))
    (:syntax (emit builder +re-syntaxspec+ (second node)))
    (:not-syntax (emit builder +re-notsyntaxspec+ (second node)))
    (:backref (emit builder +re-duplicate+ (second node)))
    (:assert (emit builder (assertion-op (second node))))))

;;; Smart loop resolution

(defun decide-smart-loop (insns index consts &optional multiline)
  (let ((insn (aref insns index)))
    (setf (insn-op insn)
          (if (mutually-exclusive-p insns (1+ index) (insn-target-pos insn) consts multiline)
              :ofks
              +re-on-failure-jump+))))

(defun skip-instruction (body consts case-fold utf8)
  (let ((op (insn-op body))
        (a (insn-a body)))
    (cond ((eql op +re-anychar+) (values +re-skip-anychar+ 0))
          ((eql op +re-charset+) (values +re-skip-charset+ a))
          ((eql op +re-exactn+)
           (let* ((lit (the ub8-vector (aref consts a)))
                  (cs (make-single-charset (aref lit 0))))
             (prepare-charset-skip cs case-fold utf8)
             (values +re-skip-charset+ (vector-push-extend cs consts))))
          ((eql op +re-syntaxspec+) (values +re-skip-syntax+ a))
          ((eql op +re-notsyntaxspec+) (values +re-skip-notsyntax+ a))
          (t (error "A loop over what is no character: ~S" op)))))

(defun make-skip-loop (insns index consts case-fold utf8)
  (let ((insn (aref insns index))
        (body (aref insns (1+ index)))
        (jump (aref insns (+ index 2))))
    (multiple-value-bind (op a) (skip-instruction body consts case-fold utf8)
      (setf (insn-op insn) op
            (insn-a insn) a
            (insn-target insn) nil
            (insn-op body) :deleted
            (insn-op jump) :deleted))))

(defun resolve-smart-loops (insns consts smart case-fold utf8 &optional multiline)
  (dolist (index smart)
    (decide-smart-loop insns index consts multiline))
  (dolist (index smart)
    (when (eq (op-at insns index) :ofks)
      (make-skip-loop insns index consts case-fold utf8))))

(defun generate-code (ast case-fold utf8 &optional multiline)
  (let ((builder (make-code-builder case-fold utf8)))
    (emit-node builder ast)
    (emit builder +re-succeed+)
    (resolve-smart-loops (builder-insns builder)
                         (builder-consts builder)
                         (builder-smart builder)
                         case-fold
                         utf8
                         multiline)
    (values (builder-insns builder)
            (builder-consts builder)
            (builder-counters builder))))

;;; Word assembly

(defun instruction-addresses (insns)
  (let ((addresses (make-array (1+ (length insns)) :element-type 'fixnum))
        (total 0))
    (dotimes (i (length insns))
      (setf (aref addresses i) total)
      (unless (eq (op-at insns i) :deleted)
        (incf total (insn-size (aref insns i)))))
    (setf (aref addresses (length insns)) total)
    addresses))

(declaim (inline jump-distance u32))
(defun jump-distance (insn at addresses)
  (- (aref addresses (insn-target-pos insn)) at))

(defun u32 (number)
  (logand number #xffffffff))

(defun write-insn (insn words at addresses)
  (let ((op (insn-op insn)))
    (setf (aref words at)
          (re-word op (if (eq (svref *re-opcode-kinds* op) :jump)
                          (jump-distance insn at addresses)
                          (insn-a insn))))
    (cond ((eql op +re-counter-loop+)
           (setf (aref words (+ at 1)) (u32 (insn-b insn))
                 (aref words (+ at 2)) (u32 (insn-c insn))
                 (aref words (+ at 3)) (u32 (jump-distance insn at addresses))))
          ((eql op +re-counter-next+)
           (setf (aref words (+ at 1)) (u32 (jump-distance insn at addresses)))))))

(defun assemble-code (insns)
  (let* ((addresses (instruction-addresses insns))
         (words (make-array (aref addresses (length insns))
                            :element-type '(unsigned-byte 32) :initial-element 0)))
    (dotimes (i (length insns) words)
      (unless (eq (op-at insns i) :deleted)
        (write-insn (aref insns i) words (aref addresses i) addresses)))))

(defun compile-regexp (pattern &key (dialect :bre) case-fold posix
                                    (utf8 t) (line-delim 10) multiline)
  "Compile PATTERN (string or UB8-VECTOR) into a COMPILED-REGEXP.
DIALECT is :BRE (default) or :ERE. POSIX defaults to NIL (leftmost-first)."
  (let* ((case-fold (and case-fold t))
         (posix (and posix t))
         (utf8 (and utf8 t))
         (multiline (and multiline t))
         (codes (pattern-codes pattern utf8))
         (pat-str (if (stringp pattern)
                      (coerce pattern 'simple-string)
                      (map 'simple-string #'code-char pattern))))
    (multiple-value-bind (ast group-count)
        (parse-regexp codes :dialect dialect :case-fold case-fold
                            :posix posix :utf8 utf8)
      (multiple-value-bind (insns consts counters)
          (generate-code ast case-fold utf8 multiline)
        (let ((regexp (make-compiled-regexp
                       :pattern pat-str
                       :dialect dialect
                       :case-fold case-fold
                       :posix posix
                       :utf8 utf8
                       :line-delim line-delim
                       :multiline multiline
                       :ops (assemble-code insns)
                       :consts (coerce consts 'simple-vector)
                       :group-count group-count
                       :counter-count counters
                       :ast ast)))
          (analyze-regexp regexp)
          (compile-regexp-jit regexp)
          regexp)))))

;;; regex-compile.cl ends here

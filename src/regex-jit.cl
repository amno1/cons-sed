;;; regex-jit.cl --- x86-64 native code emitter & direct-call VOP for sed regexps

(in-package :sed.api)

(declaim (optimize (speed 3) (safety 1)))

#+x86-64
(eval-when (:compile-toplevel :load-toplevel :execute)
  (sb-c:defknown %call-regex-jit
      (sb-sys:system-area-pointer sb-sys:system-area-pointer
       fixnum fixnum fixnum fixnum
       sb-sys:system-area-pointer)
      fixnum
      (sb-c:always-translatable)
    :overwrite-fndb-silently t)

  (sb-c:define-vop (%call-regex-jit)
    (:translate %call-regex-jit)
    (:policy :fast-safe)
    (:args (code  :scs (sb-vm::sap-reg))
           (sap   :scs (sb-vm::sap-reg))
           (start :scs (sb-vm::signed-reg))
           (beg   :scs (sb-vm::signed-reg))
           (end   :scs (sb-vm::signed-reg))
           (stop  :scs (sb-vm::signed-reg))
           (regs  :scs (sb-vm::sap-reg)))
    (:arg-types sb-vm::system-area-pointer sb-vm::system-area-pointer
                sb-vm::signed-num sb-vm::signed-num sb-vm::signed-num sb-vm::signed-num
                sb-vm::system-area-pointer)
    (:temporary (:sc sb-vm::signed-reg   :offset sb-vm::rax-offset :from :eval :to (:result 0) :target res) rax)
    (:temporary (:sc sb-vm::sap-reg      :offset sb-vm::rdi-offset :from :eval :to :result) rdi)
    (:temporary (:sc sb-vm::signed-reg   :offset sb-vm::rsi-offset :from :eval :to :result) rsi)
    (:temporary (:sc sb-vm::signed-reg   :offset sb-vm::rdx-offset :from :eval :to :result) rdx)
    (:temporary (:sc sb-vm::signed-reg   :offset sb-vm::rcx-offset :from :eval :to :result) rcx)
    (:temporary (:sc sb-vm::signed-reg   :offset sb-vm::r8-offset  :from :eval :to :result) r8)
    (:temporary (:sc sb-vm::sap-reg      :offset sb-vm::r9-offset  :from :eval :to :result) r9)
    (:temporary (:sc sb-vm::unsigned-reg :offset sb-vm::r10-offset :from :eval :to :result) r10)
    (:temporary (:sc sb-vm::unsigned-reg :offset sb-vm::r11-offset :from :eval :to :result) r11)
    (:ignore r10 r11)
    (:results (res :scs (sb-vm::signed-reg)))
    (:result-types sb-vm::signed-num)
    (:generator 10
      ;; Push all 7 register args before loading SysV GPRs so any overlap is safe.
      (sb-assem:inst push code)
      (sb-assem:inst push regs)
      (sb-assem:inst push stop)
      (sb-assem:inst push end)
      (sb-assem:inst push beg)
      (sb-assem:inst push start)
      (sb-assem:inst push sap)
      (sb-assem:inst pop rdi)
      (sb-assem:inst pop rsi)
      (sb-assem:inst pop rdx)
      (sb-assem:inst pop rcx)
      (sb-assem:inst pop r8)
      (sb-assem:inst pop r9)
      (sb-assem:inst pop rax)
      (sb-assem:inst call rax)
      (unless (sb-c:location= res rax)
        (sb-assem:inst mov res rax)))))

#+x86-64
(progn
  (defun %call-regex-jit (code sap start beg end stop regs)
    (declare (type sb-sys:system-area-pointer code sap regs)
             (type fixnum start beg end stop)
             (optimize (speed 3) (safety 0)))
    (%call-regex-jit code sap start beg end stop regs))

  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (sb-alien:define-alien-routine ("mprotect" %mprotect) sb-alien:int
      (addr sb-sys:system-area-pointer)
      (len sb-alien:unsigned-long)
      (prot sb-alien:int)))

  (defconstant +jit-bt-stack-bytes+ 8192
    "Maximum bytes of machine stack used for JIT backtrack frames (~341 frames).")

  (defvar *regex-jit-enabled* t
    "When NIL, disable x86-64 regex JIT regardless of SED_NO_JIT.")

  (defun %regex-jit-enabled-p ()
    (and *regex-jit-enabled*
         (let ((v (sb-ext:posix-getenv "SED_NO_JIT")))
           (not (and v (plusp (length v)))))))

  (defun %make-static-ascii-charset (pred negated)
    (let ((lo 0) (hi 0))
      (dotimes (c 128)
        (when (funcall pred c)
          (if (< c 64)
              (setf lo (logior lo (ash 1 c)))
              (setf hi (logior hi (ash 1 (- c 64)))))))
      (make-re-charset :lo lo :hi hi :negated negated)))

  (defparameter *jit-ascii-word-cs*
    (%make-static-ascii-charset (lambda (c) (word-code-p c nil)) nil))
  (defparameter *jit-ascii-notword-cs*
    (%make-static-ascii-charset (lambda (c) (word-code-p c nil)) t))
  (defparameter *jit-ascii-space-cs*
    (%make-static-ascii-charset (lambda (c) (space-code-p c nil)) nil))
  (defparameter *jit-ascii-notspace-cs*
    (%make-static-ascii-charset (lambda (c) (space-code-p c nil)) t))

  (defstruct (x64-buf (:conc-name xb-) (:copier nil))
    (bytes (make-array 256 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0))
    (fixups nil :type list))            ; (patch-offset . label-key)

  (declaim (inline xb-pos xb-u8 xb-u32 xb-u64))
  (defun xb-pos (xb)
    (fill-pointer (xb-bytes xb)))

  (defun xb-u8 (xb b)
    (vector-push-extend (logand b #xff) (xb-bytes xb)))

  (defun xb-bytes* (xb &rest bs)
    (dolist (b bs) (xb-u8 xb b)))

  (defun xb-u32 (xb v)
    (xb-u8 xb v)
    (xb-u8 xb (ash v -8))
    (xb-u8 xb (ash v -16))
    (xb-u8 xb (ash v -24)))

  (defun xb-u64 (xb v)
    (xb-u32 xb (ldb (byte 32 0) v))
    (xb-u32 xb (ldb (byte 32 32) v)))

  (defun xb-jcc32 (xb op2 label)
    "Emit 0F OP2 rel32 conditional jump to LABEL."
    (xb-u8 xb #x0f)
    (xb-u8 xb op2)
    (push (cons (xb-pos xb) label) (xb-fixups xb))
    (xb-u32 xb 0))

  (defun xb-jmp32 (xb label)
    (xb-u8 xb #xe9)
    (push (cons (xb-pos xb) label) (xb-fixups xb))
    (xb-u32 xb 0))

  (defun xb-lea-r10-rip (xb label)
    "Emit: lea r10, [rip + rel32(LABEL)]."
    (xb-bytes* xb #x4c #x8d #x15)
    (push (cons (xb-pos xb) label) (xb-fixups xb))
    (xb-u32 xb 0))

  (defun xb-lea-rax-rip (xb label)
    "Emit: lea rax, [rip + rel32(LABEL)]."
    (xb-bytes* xb #x48 #x8d #x05)
    (push (cons (xb-pos xb) label) (xb-fixups xb))
    (xb-u32 xb 0))

  (defun xb-patch (xb label-table)
    (let ((buf (xb-bytes xb)))
      (dolist (fx (xb-fixups xb))
        (let* ((at (car fx))
               (target (or (gethash (cdr fx) label-table)
                           (error "Unresolved JIT label: ~S" (cdr fx))))
               (rel (- target (+ at 4))))
          (setf (aref buf at)       (logand rel #xff)
                (aref buf (+ at 1)) (logand (ash rel -8) #xff)
                (aref buf (+ at 2)) (logand (ash rel -16) #xff)
                (aref buf (+ at 3)) (logand (ash rel -24) #xff))))))

  ;;; Low-level emitters (rdi=sap, rsi=pos, rdx=beg, rcx=end, r8=stop, r9=regs)

  (defun emit-check-avail (xb need fail-label)
    (cond
      ((= need 1)
       ;; cmp rsi, r8 ; jae fail
       (xb-bytes* xb #x4c #x39 #xc6)
       (xb-jcc32 xb #x83 fail-label))
      (t
       ;; lea r10, [rsi + need] ; cmp r10, r8 ; ja fail
       (xb-bytes* xb #x4c #x8d #x96)
       (xb-u32 xb need)
       (xb-bytes* xb #x4d #x39 #xc2)
       (xb-jcc32 xb #x87 fail-label))))

  (defun emit-exactn (xb lit case-fold fail-label)
    (declare (type ub8-vector lit))
    (let ((len (length lit))
          (off 0))
      (when (zerop len)
        (return-from emit-exactn nil))
      (emit-check-avail xb len fail-label)
      (if (not case-fold)
          (progn
            (loop while (<= (+ off 4) len)
                  for imm = (logior (aref lit off)
                                    (ash (aref lit (+ off 1)) 8)
                                    (ash (aref lit (+ off 2)) 16)
                                    (ash (aref lit (+ off 3)) 24))
                  do (if (zerop off)
                         (xb-bytes* xb #x81 #x3c #x37)
                         (progn
                           (xb-bytes* xb #x81 #xbc #x37)
                           (xb-u32 xb off)))
                     (xb-u32 xb imm)
                     (xb-jcc32 xb #x85 fail-label)
                     (incf off 4))
            (loop while (< off len)
                  do (if (zerop off)
                         (xb-bytes* xb #x80 #x3c #x37 (aref lit off))
                         (progn
                           (xb-bytes* xb #x80 #xbc #x37)
                           (xb-u32 xb off)
                           (xb-u8 xb (aref lit off))))
                     (xb-jcc32 xb #x85 fail-label)
                     (incf off)))
          (loop while (< off len)
                for b = (aref lit off)
                do (if (<= 97 b 122)
                       (progn
                         ;; movzx eax, byte [rdi + rsi + off] ; or al, 32 ; cmp al, b ; jne fail
                         (if (zerop off)
                             (xb-bytes* xb #x0f #xb6 #x04 #x37)
                             (progn
                               (xb-bytes* xb #x0f #xb6 #x84 #x37)
                               (xb-u32 xb off)))
                         (xb-bytes* xb #x0c #x20 #x3c b)
                         (xb-jcc32 xb #x85 fail-label))
                       (progn
                         (if (zerop off)
                             (xb-bytes* xb #x80 #x3c #x37 b)
                             (progn
                               (xb-bytes* xb #x80 #xbc #x37)
                               (xb-u32 xb off)
                               (xb-u8 xb b)))
                         (xb-jcc32 xb #x85 fail-label)))
                   (incf off)))
      ;; add rsi, len
      (cond
        ((= len 1) (xb-bytes* xb #x48 #xff #xc6))
        ((< len 128) (xb-bytes* xb #x48 #x83 #xc6 len))
        (t (xb-bytes* xb #x48 #x81 #xc6) (xb-u32 xb len)))))

  (defun emit-charset-test (xb cs case-fold labels fail-label)
    "Test byte in EAX against ASCII-only RE-CHARSET CS; jump to FAIL-LABEL on miss."
    (let* ((raw-bits (logior (cs-lo cs) (ash (cs-hi cs) 64)))
           (bits (%fold-ascii-bits raw-bits case-fold))
           (lo64 (ldb (byte 64 0) bits))
           (hi64 (ldb (byte 64 64) bits))
           (neg (cs-negated cs))
           (hi-lbl (gensym "HI"))
           (ok-lbl (gensym "OK")))
      (multiple-value-bind (rlo rspan)
          (unless neg (%single-ascii-range bits))
        (cond
          (rlo
           (when (plusp rlo)
             (xb-bytes* xb #x83 #xe8 rlo))
           (xb-bytes* xb #x83 #xf8 rspan)
           (xb-jcc32 xb #x87 fail-label))
          (neg
           (xb-bytes* xb #x83 #xf8 #x7f)
           (xb-jcc32 xb #x87 ok-lbl)
           (xb-bytes* xb #x83 #xf8 #x40)
           (xb-jcc32 xb #x83 hi-lbl)
           (xb-bytes* xb #x49 #xbb) (xb-u64 xb lo64)
           (xb-bytes* xb #x49 #x0f #xa3 #xc3)
           (xb-jcc32 xb #x82 fail-label)
           (xb-jmp32 xb ok-lbl)
           (setf (gethash hi-lbl labels) (xb-pos xb))
           (xb-bytes* xb #x49 #xbb) (xb-u64 xb hi64)
           (xb-bytes* xb #x49 #x0f #xa3 #xc3)
           (xb-jcc32 xb #x82 fail-label)
           (setf (gethash ok-lbl labels) (xb-pos xb)))
          (t
           (xb-bytes* xb #x83 #xf8 #x7f)
           (xb-jcc32 xb #x87 fail-label)
           (cond
             ((zerop hi64)
              (xb-bytes* xb #x83 #xf8 #x40)
              (xb-jcc32 xb #x83 fail-label)
              (xb-bytes* xb #x49 #xbb) (xb-u64 xb lo64)
              (xb-bytes* xb #x49 #x0f #xa3 #xc3)
              (xb-jcc32 xb #x83 fail-label))
             ((zerop lo64)
              (xb-bytes* xb #x83 #xf8 #x40)
              (xb-jcc32 xb #x82 fail-label)
              (xb-bytes* xb #x49 #xbb) (xb-u64 xb hi64)
              (xb-bytes* xb #x49 #x0f #xa3 #xc3)
              (xb-jcc32 xb #x83 fail-label))
             (t
              (xb-bytes* xb #x83 #xf8 #x40)
              (xb-jcc32 xb #x83 hi-lbl)
              (xb-bytes* xb #x49 #xbb) (xb-u64 xb lo64)
              (xb-bytes* xb #x49 #x0f #xa3 #xc3)
              (xb-jcc32 xb #x83 fail-label)
              (xb-jmp32 xb ok-lbl)
              (setf (gethash hi-lbl labels) (xb-pos xb))
              (xb-bytes* xb #x49 #xbb) (xb-u64 xb hi64)
              (xb-bytes* xb #x49 #x0f #xa3 #xc3)
              (xb-jcc32 xb #x83 fail-label)
              (setf (gethash ok-lbl labels) (xb-pos xb)))))))))

  (defun emit-store-reg (xb slot)
    "Store SBCL-tagged fixnum RSI into registers[SLOT] at [r9 + 8*slot]."
    (xb-bytes* xb #x49 #x89 #xf2)
    (when (plusp sb-vm:n-fixnum-tag-bits)
      (xb-bytes* xb #x49 #xc1 #xe2 sb-vm:n-fixnum-tag-bits))
    (xb-bytes* xb #x4d #x89 #x91)
    (xb-u32 xb (* 8 slot)))

  (defun emit-save-reg-undo (xb regnum labels)
    "Push register-undo frame when a backtrack choice is active (rsp < rbx)."
    (let ((skip (gensym "SRU"))
          (slot (* 2 regnum)))
      ;; cmp rsp, rbx ; jae skip
      (xb-bytes* xb #x48 #x39 #xdc)
      (xb-jcc32 xb #x83 skip)
      ;; cmp rsp, r14 ; jbe :overflow
      (xb-bytes* xb #x4c #x39 #xf4)
      (xb-jcc32 xb #x86 :overflow)
      ;; mov r10, [r9 + 8*slot] ; mov r11, [r9 + 8*slot + 8]
      (xb-bytes* xb #x4d #x8b #x91) (xb-u32 xb (* 8 slot))
      (xb-bytes* xb #x4d #x8b #x99) (xb-u32 xb (+ (* 8 slot) 8))
      ;; push r11 (val2=old_end) ; push r10 (val1=old_start) ; push tag
      (xb-bytes* xb #x41 #x53 #x41 #x52 #x68)
      (xb-u32 xb (logior (ash slot 2) 1))
      (setf (gethash skip labels) (xb-pos xb))))

  (defun emit-save-counter-undo (xb cnum labels)
    "Push counter-undo frame when a backtrack choice is active (rsp < rbx)."
    (let ((skip (gensym "SCU")))
      (xb-bytes* xb #x48 #x39 #xdc)
      (xb-jcc32 xb #x83 skip)
      (xb-bytes* xb #x4c #x39 #xf4)
      (xb-jcc32 xb #x86 :overflow)
      ;; mov r11, [rbx + 8*cnum] ; push 0 ; push r11 ; push tag
      (xb-bytes* xb #x4c #x8b #x9b) (xb-u32 xb (* 8 cnum))
      (xb-bytes* xb #x6a #x00 #x41 #x53 #x68)
      (xb-u32 xb (logior (ash cnum 2) 2))
      (setf (gethash skip labels) (xb-pos xb))))

  (defun %jit-analyze-ops (regexp)
    "Return (VALUES ELIGIBLE-P HAS-BACKTRACK-P) for REGEXP."
    (when (or (not (%regex-jit-enabled-p))
              (re-posix regexp))
      (return-from %jit-analyze-ops (values nil nil)))
    (let ((ops (re-ops regexp))
          (consts (re-consts regexp))
          (utf8 (re-utf8 regexp))
          (case-fold (re-case-fold regexp))
          (nops (length (re-ops regexp)))
          (has-bt nil)
          (pc 0))
      (when (zerop nops)
        (return-from %jit-analyze-ops (values nil nil)))
      (loop while (< pc nops)
            for word = (aref ops pc)
            for op = (re-word-op word)
            for a = (re-word-operand word)
            do (let ((ok
                       (cond
                         ((or (= op +re-no-op+) (= op +re-succeed+)
                              (= op +re-anychar+) (= op +re-skip-anychar+)
                              (= op +re-begline+) (= op +re-endline+)
                              (= op +re-begbuf+) (= op +re-endbuf+)
                              (= op +re-jump+))
                          t)
                         ((or (= op +re-start-memory+) (= op +re-stop-memory+))
                          (<= 1 a +re-max-regnum+))
                         ((= op +re-on-failure-jump+)
                          (setf has-bt t)
                          t)
                         ((or (= op +re-counter-reset+)
                              (= op +re-counter-loop+)
                              (= op +re-counter-next+))
                          (setf has-bt t)
                          t)
                         ((= op +re-exactn+)
                          (let ((lit (the ub8-vector (svref consts a))))
                            (or (not case-fold)
                                (every (lambda (b) (and (< b 128) (not (<= 65 b 90)))) lit))))
                         ((or (= op +re-syntaxspec+) (= op +re-notsyntaxspec+)
                              (= op +re-skip-syntax+) (= op +re-skip-notsyntax+))
                          (not utf8))
                         ((or (= op +re-charset+) (= op +re-skip-charset+))
                          (let ((cs (the re-charset (svref consts a))))
                            (and (%ascii-only-charset-p cs utf8)
                                 (or (not utf8) (not (cs-negated cs))))))
                         (t nil))))
                 (unless ok
                   (return-from %jit-analyze-ops (values nil nil))))
               (incf pc (1+ (the fixnum (svref *re-opcode-extras* op)))))
      (values t has-bt)))

  (defun %jit-syntax-cs (class negated)
    (if (= class +sword+)
        (if negated *jit-ascii-notword-cs* *jit-ascii-word-cs*)
        (if negated *jit-ascii-notspace-cs* *jit-ascii-space-cs*)))

  (defun %jit-pos-ascii-cs (op a consts utf8)
    (let ((cs (cond ((= op +re-charset+) (the re-charset (svref consts a)))
                    ((and (not utf8) (= op +re-syntaxspec+)) (%jit-syntax-cs a nil))
                    ((and (not utf8) (= op +re-notsyntaxspec+)) (%jit-syntax-cs a t))
                    (t nil))))
      (when (and cs (not (cs-negated cs)) (%ascii-only-charset-p cs utf8))
        cs)))

  (defun %jit-fail-skip-pc (ops consts nops utf8 case-fold)
    "Return index of leading skip-* opcode when deterministic P = [cs]+ <disjoint>
can return -(p + 3) on failure past [cs]+ so callers jump straight to p + 1."
    (let ((pc 0))
      (loop while (and (< pc nops)
                       (let ((op (re-word-op (aref ops pc))))
                         (or (= op +re-no-op+) (= op +re-start-memory+))))
            do (incf pc))
      (when (< (+ pc 2) nops)
        (let* ((w0 (aref ops pc))
               (w1 (aref ops (1+ pc)))
               (op0 (re-word-op w0))
               (a0 (re-word-operand w0))
               (op1 (re-word-op w1))
               (a1 (re-word-operand w1))
               (cs0 (%jit-pos-ascii-cs op0 a0 consts utf8))
               (same-loop
                 (and cs0
                      (or (and (= op0 +re-charset+) (= op1 +re-skip-charset+)
                               (%charset-equivalent-p cs0 (the re-charset (svref consts a1))))
                          (and (= op0 +re-syntaxspec+) (= op1 +re-skip-syntax+) (= a0 a1))
                          (and (= op0 +re-notsyntaxspec+) (= op1 +re-skip-notsyntax+) (= a0 a1))))))
          (when same-loop
            (let* ((skip-pc (1+ pc))
                   (cs0-bits (%fold-ascii-bits (logior (cs-lo cs0) (ash (cs-hi cs0) 64))
                                               case-fold))
                   (after (1+ skip-pc)))
              (loop while (and (< after nops)
                               (let ((op (re-word-op (aref ops after))))
                                 (or (= op +re-no-op+)
                                     (= op +re-start-memory+)
                                     (= op +re-stop-memory+))))
                    do (incf after))
              (when (< after nops)
                (let* ((wa (aref ops after))
                       (opa (re-word-op wa))
                       (aa (re-word-operand wa))
                       (disjoint
                         (cond
                           ((= opa +re-exactn+)
                            (let ((lit (the ub8-vector (svref consts aa))))
                              (and (plusp (length lit))
                                   (let ((b0 (aref lit 0)))
                                     (or (>= b0 128)
                                         (not (logbitp b0 cs0-bits)))))))
                           (t
                            (let ((csa (%jit-pos-ascii-cs opa aa consts utf8)))
                              (and csa
                                   (zerop (logand cs0-bits
                                                  (%fold-ascii-bits
                                                   (logior (cs-lo csa) (ash (cs-hi csa) 64))
                                                   case-fold)))))))))
                  (when (and disjoint
                             ;; Ensure RDX (BEG) is dead from AFTER onward.
                             (loop for k from after below nops
                                   for step = (1+ (the fixnum (svref *re-opcode-extras*
                                                                     (re-word-op (aref ops k)))))
                                   for opk = (re-word-op (aref ops k))
                                   never (or (= opk +re-begline+) (= opk +re-begbuf+))
                                   do (incf k (1- step))))
                    skip-pc)))))))))

  (defconstant +jit-most-failures+ 2000
    "The number of failures after which the code leaves a match to the
interpreter, which does not try a choice twice.")

  (defun compile-regexp-jit (regexp)
    "Compile REGEXP bytecode to native x86-64 machine code on an RX mmap page.
Populates RE-JIT-SAP / RE-JIT-PF-SAP / RE-JIT-PF-SKIP on REGEXP."
    (declare (type compiled-regexp regexp)
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (multiple-value-bind (eligible has-bt) (%jit-analyze-ops regexp)
      (unless eligible
        (return-from compile-regexp-jit nil))
      (let* ((xb (make-x64-buf))
             (labels (make-hash-table :test 'eql))
             (ops (re-ops regexp))
             (consts (re-consts regexp))
             (nops (length ops))
             (delim (re-line-delim regexp))
             (multiline (re-multiline regexp))
             (case-fold (re-case-fold regexp))
             (utf8 (re-utf8 regexp))
             (groups (min (re-group-count regexp) +re-max-regnum+))
             (ncounters (re-counter-count regexp))
             ;; The counters, or else the failures left.  With counters the
             ;; interpreter could do no better.
             (counting (and has-bt (zerop ncounters)))
             (cnt-bytes (* 8 (if counting 1 ncounters)))
             (tagged-neg1 (ldb (byte 32 0) (ash -1 sb-vm:n-fixnum-tag-bits)))
             (pf (re-prefilter regexp))
             ;; Eligible for prefilter-offset entry fusion (skip already-verified ops[0]).
             (can-pf-skip (and (not has-bt)
                               (eq (pf-kind pf) :literal)
                               (zerop (pf-offset pf))
                               (eq (not (null (pf-case-fold pf)))
                                   (not (null case-fold)))
                               (> nops 1)
                               (= (re-word-op (aref ops 0)) +re-exactn+)
                               (let ((lit0 (the ub8-vector
                                                (svref consts (re-word-operand (aref ops 0)))))
                                     (plit (the ub8-vector (pf-lit pf))))
                                 (and (plusp (length lit0))
                                      (= (length lit0) (length plit))
                                      (equalp lit0 plit)
                                      (not (find delim lit0))))))
             (pf-entry-off -1)
             (pf-skip-len 0)
             (skip-pc (unless (or has-bt can-pf-skip)
                        (%jit-fail-skip-pc ops consts nops (re-utf8 regexp) case-fold)))
             (fail :fail)
             (pc 0))
        ;; Tier 2 prologue: preserve rbx/r14, allocate counter slots, set backtrack base/limit.
        (when has-bt
          ;; push rbx ; push r14
          (xb-bytes* xb #x53 #x41 #x56)
          (when (plusp cnt-bytes)
            ;; sub rsp, cnt-bytes
            (xb-bytes* xb #x48 #x81 #xec) (xb-u32 xb cnt-bytes))
          ;; mov rbx, rsp ; lea r14, [rbx - +jit-bt-stack-bytes+]
          (xb-bytes* xb #x48 #x89 #xe3)
          (xb-bytes* xb #x4c #x8d #xb3) (xb-u32 xb (- +jit-bt-stack-bytes+))
          (when counting
            ;; mov qword [rbx], failures left
            (xb-bytes* xb #x48 #xc7 #x83)
            (xb-u32 xb 0)
            (xb-u32 xb +jit-most-failures+))
          ;; Reset group registers 1..groups to tagged -1 so unmatched branches stay -1.
          (loop for g from 1 to groups
                do (xb-bytes* xb #x49 #xc7 #x81) (xb-u32 xb (* 16 g)) (xb-u32 xb tagged-neg1)
                   (xb-bytes* xb #x49 #xc7 #x81) (xb-u32 xb (+ (* 16 g) 8)) (xb-u32 xb tagged-neg1)))
        (loop while (< pc nops)
              for word = (aref ops pc)
              for op = (re-word-op word)
              for a = (re-word-operand word)
              for step = (1+ (the fixnum (svref *re-opcode-extras* op)))
              do (setf (gethash pc labels) (xb-pos xb))
                 (when (and can-pf-skip (= pc 1))
                   (setf pf-entry-off (xb-pos xb)
                         pf-skip-len (length (the ub8-vector (pf-lit pf)))))
                 (cond
                   ((= op +re-no-op+))
                   ((= op +re-succeed+)
                    (when has-bt
                      ;; mov rsp, rbx
                      (xb-bytes* xb #x48 #x89 #xdc)
                      (when (plusp cnt-bytes)
                        ;; add rsp, cnt-bytes
                        (xb-bytes* xb #x48 #x81 #xc4) (xb-u32 xb cnt-bytes))
                      ;; pop r14 ; pop rbx
                      (xb-bytes* xb #x41 #x5e #x5b))
                    ;; mov rax, rsi ; ret
                    (xb-bytes* xb #x48 #x89 #xf0 #xc3))
                   ((= op +re-exactn+)
                    (emit-exactn xb (svref consts a) case-fold fail))
                   ((= op +re-anychar+)
                    ;; Matches any char in [pos, stop), matching regex-vm semantics.
                    (emit-check-avail xb 1 fail)
                    (if (not utf8)
                        (xb-bytes* xb #x48 #xff #xc6)
                        (let ((done (gensym "UANYD"))
                              (cont (gensym "UANYC")))
                          ;; movzx eax, byte [rdi+rsi] ; inc rsi
                          (xb-bytes* xb #x0f #xb6 #x04 #x37 #x48 #xff #xc6)
                          ;; cmp al, #xc0 ; jb done (ASCII or lone continuation byte = 1 byte)
                          (xb-bytes* xb #x3c #xc0)
                          (xb-jcc32 xb #x82 done)
                          ;; cont: skip UTF-8 continuation bytes (#x80..#xbf) while rsi < r8
                          (setf (gethash cont labels) (xb-pos xb))
                          (xb-bytes* xb #x4c #x39 #xc6)
                          (xb-jcc32 xb #x83 done)
                          (xb-bytes* xb #x0f #xb6 #x04 #x37 #x24 #xc0 #x3c #x80)
                          (xb-jcc32 xb #x85 done)
                          (xb-bytes* xb #x48 #xff #xc6)
                          (xb-jmp32 xb cont)
                          (setf (gethash done labels) (xb-pos xb)))))
                   ((= op +re-skip-anychar+)
                    ;; mov rsi, r8 (consume to stop)
                    (xb-bytes* xb #x4c #x89 #xc6))
                   ((or (= op +re-charset+) (= op +re-syntaxspec+) (= op +re-notsyntaxspec+))
                    (let ((cs (cond ((= op +re-charset+) (svref consts a))
                                    ((= op +re-syntaxspec+) (%jit-syntax-cs a nil))
                                    (t (%jit-syntax-cs a t)))))
                      (emit-check-avail xb 1 fail)
                      (xb-bytes* xb #x0f #xb6 #x04 #x37)
                      (emit-charset-test xb cs case-fold labels fail)
                      (xb-bytes* xb #x48 #xff #xc6)))
                   ((or (= op +re-skip-charset+) (= op +re-skip-syntax+) (= op +re-skip-notsyntax+))
                    (let ((cs (cond ((= op +re-skip-charset+) (svref consts a))
                                    ((= op +re-skip-syntax+) (%jit-syntax-cs a nil))
                                    (t (%jit-syntax-cs a t))))
                          (top (gensym "SC"))
                          (done (gensym "SCD")))
                      (setf (gethash top labels) (xb-pos xb))
                      (emit-check-avail xb 1 done)
                      (xb-bytes* xb #x0f #xb6 #x04 #x37)
                      (emit-charset-test xb cs case-fold labels done)
                      (xb-bytes* xb #x48 #xff #xc6)
                      (xb-jmp32 xb top)
                      (setf (gethash done labels) (xb-pos xb))))
                   ((= op +re-begbuf+)
                    (xb-bytes* xb #x48 #x39 #xd6)
                    (xb-jcc32 xb #x85 fail))
                   ((= op +re-endbuf+)
                    (xb-bytes* xb #x48 #x39 #xce)
                    (xb-jcc32 xb #x85 fail))
                   ((= op +re-begline+)
                    (if (not multiline)
                        (progn
                          (xb-bytes* xb #x48 #x39 #xd6)
                          (xb-jcc32 xb #x85 fail))
                        (let ((ok (gensym "BOL")))
                          (xb-bytes* xb #x48 #x39 #xd6)
                          (xb-jcc32 xb #x84 ok)
                          (xb-bytes* xb #x80 #x7c #x37 #xff delim)
                          (xb-jcc32 xb #x85 fail)
                          (setf (gethash ok labels) (xb-pos xb)))))
                   ((= op +re-endline+)
                    (if (not multiline)
                        (progn
                          (xb-bytes* xb #x48 #x39 #xce)
                          (xb-jcc32 xb #x85 fail))
                        (let ((ok (gensym "EOL")))
                          (xb-bytes* xb #x48 #x39 #xce)
                          (xb-jcc32 xb #x84 ok)
                          (xb-bytes* xb #x80 #x3c #x37 delim)
                          (xb-jcc32 xb #x85 fail)
                          (setf (gethash ok labels) (xb-pos xb)))))
                   ((= op +re-start-memory+)
                    (when has-bt
                      (emit-save-reg-undo xb a labels))
                    (emit-store-reg xb (* 2 a)))
                   ((= op +re-stop-memory+)
                    (emit-store-reg xb (1+ (* 2 a))))
                   ((= op +re-jump+)
                    (xb-jmp32 xb (+ pc a)))
                   ((= op +re-on-failure-jump+)
                    ;; cmp rsp, r14 ; jbe :overflow
                    (xb-bytes* xb #x4c #x39 #xf4)
                    (xb-jcc32 xb #x86 :overflow)
                    ;; lea r10, [rip + target] ; push r10 ; push rsi ; push 0
                    (xb-lea-r10-rip xb (+ pc a))
                    (xb-bytes* xb #x41 #x52 #x56 #x6a #x00))
                   ((= op +re-counter-reset+)
                    (emit-save-counter-undo xb a labels)
                    ;; mov qword [rbx + 8*a], 0
                    (xb-bytes* xb #x48 #xc7 #x83) (xb-u32 xb (* 8 a)) (xb-u32 xb 0))
                   ((= op +re-counter-loop+)
                    (let ((minimum (re-signed-32 (aref ops (+ pc 1))))
                          (maximum (re-signed-32 (aref ops (+ pc 2))))
                          (exit-pc (+ pc (re-signed-32 (aref ops (+ pc 3)))))
                          (body-lbl (gensym "CLB"))
                          (scan-lbl (gensym "CLS"))
                          (next-lbl (gensym "CLN"))
                          (push-lbl (gensym "CLP")))
                      ;; mov r11, [rbx + 8*a]
                      (xb-bytes* xb #x4c #x8b #x9b) (xb-u32 xb (* 8 a))
                      ;; cmp r11, minimum ; jl body
                      (when (plusp minimum)
                        (xb-bytes* xb #x49 #x81 #xfb) (xb-u32 xb minimum)
                        (xb-jcc32 xb #x8c body-lbl))
                      ;; if max >= 0: cmp r11, maximum ; jge exit
                      (when (>= maximum 0)
                        (xb-bytes* xb #x49 #x81 #xfb) (xb-u32 xb maximum)
                        (xb-jcc32 xb #x8d exit-pc))
                      ;; Loop detection: scan choice frames for (pos == rsi, target == exit_rip).
                      (xb-lea-rax-rip xb exit-pc)
                      ;; mov r10, rsp
                      (xb-bytes* xb #x49 #x89 #xe2)
                      (setf (gethash scan-lbl labels) (xb-pos xb))
                      ;; cmp r10, rbx ; jae push-lbl
                      (xb-bytes* xb #x49 #x39 #xda)
                      (xb-jcc32 xb #x83 push-lbl)
                      ;; cmp qword [r10], 0 ; jne next-lbl
                      (xb-bytes* xb #x49 #x83 #x3a #x00)
                      (xb-jcc32 xb #x85 next-lbl)
                      ;; cmp [r10 + 8], rsi ; jne next-lbl
                      (xb-bytes* xb #x49 #x39 #x72 #x08)
                      (xb-jcc32 xb #x85 next-lbl)
                      ;; cmp [r10 + 16], rax ; je exit-pc
                      (xb-bytes* xb #x49 #x39 #x42 #x10)
                      (xb-jcc32 xb #x84 exit-pc)
                      (setf (gethash next-lbl labels) (xb-pos xb))
                      ;; add r10, 24 ; jmp scan-lbl
                      (xb-bytes* xb #x49 #x83 #xc2 #x18)
                      (xb-jmp32 xb scan-lbl)
                      (setf (gethash push-lbl labels) (xb-pos xb))
                      ;; Push choice (exit_rip, rsi, 0)
                      (xb-bytes* xb #x4c #x39 #xf4)
                      (xb-jcc32 xb #x86 :overflow)
                      (xb-bytes* xb #x50 #x56 #x6a #x00)
                      (setf (gethash body-lbl labels) (xb-pos xb))))
                   ((= op +re-counter-next+)
                    (let ((head-pc (+ pc (re-signed-32 (aref ops (+ pc 1))))))
                      (emit-save-counter-undo xb a labels)
                      ;; inc qword [rbx + 8*a] ; jmp head-pc
                      (xb-bytes* xb #x48 #xff #x83) (xb-u32 xb (* 8 a))
                      (xb-jmp32 xb head-pc))))
                 (when (and skip-pc (= pc skip-pc))
                   ;; mov rdx, rsi ; redirect later failures to :fail-skip => -(p + 3)
                   (xb-bytes* xb #x48 #x89 #xf2)
                   (setf fail :fail-skip))
                 (incf pc step))
        ;; Fail / backtrack epilogue
        (setf (gethash :fail labels) (xb-pos xb))
        (if (not has-bt)
            (progn
              ;; mov rax, -1 ; ret
              (xb-bytes* xb #x48 #xc7 #xc0 #xff #xff #xff #xff #xc3)
              (when skip-pc
                (setf (gethash :fail-skip labels) (xb-pos xb))
                ;; lea rax, [rdx + 3] ; neg rax ; ret
                (xb-bytes* xb #x48 #x8d #x42 #x03 #x48 #xf7 #xd8 #xc3)))
            (let ((fail-done (gensym "FD"))
                  (fail-undo (gensym "FU"))
                  (fail-cnt  (gensym "FC")))
              ;; cmp rsp, rbx ; je fail-done
              (xb-bytes* xb #x48 #x39 #xdc)
              (xb-jcc32 xb #x84 fail-done)
              ;; pop r10 (tag) ; pop r11 (val1) ; pop rax (val2)
              (xb-bytes* xb #x41 #x5a #x41 #x5b #x58)
              ;; test r10, r10 ; jnz fail-undo
              (xb-bytes* xb #x4d #x85 #xd2)
              (xb-jcc32 xb #x85 fail-undo)
              (when counting
                ;; sub qword [rbx], 1 ; jz :overflow
                (xb-bytes* xb #x48 #x83 #xab)
                (xb-u32 xb 0)
                (xb-u8 xb 1)
                (xb-jcc32 xb #x84 :overflow))
              ;; mov rsi, r11 ; jmp rax
              (xb-bytes* xb #x4c #x89 #xde #xff #xe0)
              (setf (gethash fail-undo labels) (xb-pos xb))
              (when (plusp ncounters)
                ;; test r10b, 1 ; jz fail-cnt
                (xb-bytes* xb #x41 #xf6 #xc2 #x01)
                (xb-jcc32 xb #x84 fail-cnt))
              ;; shr r10, 2 ; mov [r9 + r10*8], r11 ; mov [r9 + r10*8 + 8], rax ; jmp fail
              (xb-bytes* xb #x49 #xc1 #xea #x02)
              (xb-bytes* xb #x4f #x89 #x1c #xd1)
              (xb-bytes* xb #x4b #x89 #x44 #xd1 #x08)
              (xb-jmp32 xb fail)
              (when (plusp ncounters)
                (setf (gethash fail-cnt labels) (xb-pos xb))
                ;; shr r10, 2 ; mov [rbx + r10*8], r11 ; jmp fail
                (xb-bytes* xb #x49 #xc1 #xea #x02)
                (xb-bytes* xb #x4e #x89 #x1c #xd3)
                (xb-jmp32 xb fail))
              ;; fail-done: restore frame and return -1
              (setf (gethash fail-done labels) (xb-pos xb))
              (when (plusp cnt-bytes)
                (xb-bytes* xb #x48 #x81 #xc4) (xb-u32 xb cnt-bytes))
              (xb-bytes* xb #x41 #x5e #x5b)
              (xb-bytes* xb #x48 #xc7 #xc0 #xff #xff #xff #xff #xc3)
              ;; :overflow: unwind stack and return -2 (signals VM fallback)
              (setf (gethash :overflow labels) (xb-pos xb))
              (xb-bytes* xb #x48 #x89 #xdc)
              (when (plusp cnt-bytes)
                (xb-bytes* xb #x48 #x81 #xc4) (xb-u32 xb cnt-bytes))
              (xb-bytes* xb #x41 #x5e #x5b)
              (xb-bytes* xb #x48 #xc7 #xc0 #xfe #xff #xff #xff #xc3)))
        (xb-patch xb labels)
        (let* ((code (xb-bytes xb))
               (n (length code))
               (page-size (logandc2 (+ n 4095) 4095))
               (sap (handler-case
                        (sb-posix:mmap (null-sap) page-size
                                       (logior sb-posix:prot-read sb-posix:prot-write)
                                       (logior sb-posix:map-private sb-posix:map-anon)
                                       -1 0)
                      (error () nil))))
          (unless sap
            (return-from compile-regexp-jit nil))
          (dotimes (i n)
            (setf (sb-sys:sap-ref-8 sap i) (aref code i)))
          (unless (zerop (%mprotect sap page-size
                                    (logior sb-posix:prot-read sb-posix:prot-exec)))
            (ignore-errors (sb-posix:munmap sap page-size))
            (return-from compile-regexp-jit nil))
          (setf (re-jit-sap regexp) sap
                (re-jit-size regexp) page-size)
          (when (>= pf-entry-off 0)
            (setf (re-jit-pf-sap regexp) (sb-sys:sap+ sap pf-entry-off)
                  (re-jit-pf-skip regexp) pf-skip-len))
          (sb-ext:finalize regexp
                           (lambda ()
                             (ignore-errors (sb-posix:munmap sap page-size))))
          sap)))))

#-x86-64
(defun compile-regexp-jit (regexp)
  (declare (ignore regexp))
  nil)

;;; regex-jit.cl ends here

;;; regex.cl --- the data of the sed regexp engine: opcodes, charsets, compiled patterns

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

;; Backtracking regex bytecode engine adapted for sed (BRE / ERE / POSIX):
;;
;;   regex.cl            opcodes, charsets, classes, case-folding, cache
;;   regex-parse.cl      BRE/ERE/POSIX syntax parser to AST
;;   regex-compile.cl    AST to 32-bit bytecode + non-backtracking skip loops
;;   regex-prefilter.cl  fastmap and prefilters (:literal, :teddy, :bol, :byte*, :ascii-lut)
;;   regex-disasm.cl     human-readable bytecode disassembler
;;   regex-simd.cl       AVX-512 / AVX2 / scalar SAP & UB8 search kernels
;;   regex-vm.cl         zero-consing backtracking VM over raw SAPs / UB8 vectors

;;; Code:

(in-package :sed.api)

;;; Opcodes

(defmacro define-re-opcodes (&rest specs)
  "Define a constant +RE-NAME+ for each opcode, and tables describing them.
Each element of SPECS is a list of the name, the kind of operand and the
number of extra words of an opcode."
  (let ((constants nil)
        (index 0))
    (dolist (spec specs)
      (push `(defconstant ,(intern (concatenate 'string "+RE-" (string-upcase (string (first spec))) "+"))
               ,index)
            constants)
      (incf index))
    `(progn
       ,@(nreverse constants)
       (defparameter *re-opcode-names*
         ',(coerce (mapcar (lambda (spec) (string-downcase (string (first spec)))) specs) 'simple-vector))
       (defparameter *re-opcode-kinds*
         ',(coerce (mapcar #'second specs) 'simple-vector))
       (defparameter *re-opcode-extras*
         ',(coerce (mapcar (lambda (spec) (or (third spec) 0)) specs) 'simple-vector)))))

(define-re-opcodes
  (no-op :none)
  (succeed :none)                       ; end: the match is done
  (exactn :const)                       ; UTF-8/byte UB8-VECTOR literal
  (anychar :none)                       ; any character except newline
  (charset :const)                      ; a `re-charset' constant
  (begline :none)
  (endline :none)
  (begbuf :none)
  (endbuf :none)
  (start-memory :number)                ; start of group N
  (stop-memory :number)                 ; end of group N
  (duplicate :number)                   ; backreference to group N
  (syntaxspec :number)                  ; static class: +sword+ or +swhitespace+
  (notsyntaxspec :number)
  (wordbound :none)
  (notwordbound :none)
  (wordbeg :none)
  (wordend :none)
  (jump :jump)
  (on-failure-jump :jump)
  (on-failure-jump-loop :jump)
  (on-failure-jump-nastyloop :jump)
  (skip-anychar :none)                  ; vectorized scan to newline
  (skip-charset :const)                 ; vectorized/loop greedy charset skip
  (skip-syntax :number)
  (skip-notsyntax :number)
  (counter-reset :number)
  (counter-loop :number 3)
  (counter-next :number 1))

;; Static syntax-spec codes used by \w, \W, \s, \S
(defconstant +swhitespace+ 0)
(defconstant +sword+ 2)

(defun syntax-spec-code (letter)
  (case letter
    ((#\- #\Space) +swhitespace+)
    (#\w +sword+)
    (t nil)))

(declaim (inline re-word re-word-op re-word-operand re-signed-32))
(defun re-word (op operand)
  "Return the instruction word for the opcode OP with the operand OPERAND."
  (declare (type fixnum op operand))
  (logior op (ash (logand operand #xffffff) 8)))

(defun re-word-op (word)
  (declare (type (unsigned-byte 32) word))
  (logand word #xff))

(defun re-word-operand (word)
  "Return the signed operand of the instruction word WORD."
  (declare (type (unsigned-byte 32) word))
  (let ((value (ldb (byte 24 8) word)))
    (if (logbitp 23 value)
        (- value #x1000000)
        value)))

(defun re-signed-32 (word)
  "Return the 32-bit word WORD read as a signed number."
  (declare (type (unsigned-byte 32) word))
  (if (logbitp 31 word)
      (- word #x100000000)
      word))

;;; POSIX / Unicode character classes (backed by CHARACTER-CLASSES)

(defparameter *char-class-names*
  '(("alnum"  . 0)
    ("alpha"  . 1)
    ("blank"  . 2)
    ("cntrl"  . 3)
    ("digit"  . 4)
    ("graph"  . 5)
    ("lower"  . 6)
    ("print"  . 7)
    ("punct"  . 8)
    ("space"  . 9)
    ("upper"  . 10)
    ("xdigit" . 11)
    ("ascii"  . 12)
    ("word"   . 16)))

(declaim (inline word-code-p space-code-p))
(defun word-code-p (code &optional (utf8-p t))
  "Return true if character CODE is a word constituent (alnum or _)."
  (declare (type fixnum code))
  (if (< code 128)
      (or (<= 48 code 57)
          (<= 65 code 90)
          (= code 95)
          (<= 97 code 122))
      (when utf8-p
        (let ((ch (code-char code)))
          (and ch (word-char-p ch :unicode))))))

(defun space-code-p (code &optional (utf8-p t))
  "Return true if character CODE is whitespace."
  (declare (type fixnum code))
  (if (< code 128)
      (or (= code 32) (<= 9 code 13))
      (when (and utf8-p (/= code #x00a0))
        (let ((ch (code-char code)))
          (and ch (whitespace-char-p ch :unicode))))))

(defun char-class-p (code class &optional (utf8-p t))
  "Return true if CODE belongs to character CLASS (numbered as in *CHAR-CLASS-NAMES*)."
  (declare (type fixnum code class))
  ;; Calls into character-classes take character objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (< code 0)
    (return-from char-class-p nil))
  (let ((ch (code-char code))
        (rep (if utf8-p :unicode :ascii)))
    (unless ch
      (return-from char-class-p nil))
    (case class
      (0  (alphanumeric-char-p ch rep))
      (1  (alphabetic-char-p ch rep))
      (2  (blank-char-p ch rep))
      (3  (control-char-p ch rep))
      (4  (decimal-digit-char-p ch rep))
      (5  (visible-char-p ch rep))
      (6  (lowercase-char-p ch rep))
      (7  (printing-char-p ch rep))
      (8  (punctuation-char-p ch rep))
      (9  (and (/= code #x00a0) (whitespace-char-p ch rep)))
      (10 (uppercase-char-p ch rep))
      (11 (hex-digit-char-p ch))
      (12 (ascii-char-p ch))
      (16 (word-char-p ch rep))
      (t nil))))

;;; Static 128-byte ASCII case-folding table

(declaim (type ub8-vector +ascii-fold-table+))
(defparameter +ascii-fold-table+
  (let ((tbl (make-array 128 :element-type '(unsigned-byte 8))))
    (dotimes (i 128 tbl)
      (setf (aref tbl i) (if (<= 65 i 90) (+ i 32) i)))))

(declaim (inline fold-code))
(defun fold-code (code case-fold &optional (utf8-p t))
  "Return CODE folded to lower case when CASE-FOLD is true."
  (declare (type fixnum code))
  (cond ((not case-fold) code)
        ((< code 128) (aref +ascii-fold-table+ code))
        (utf8-p
         (let ((ch (code-char code)))
           (if ch (char-code (char-downcase ch)) code)))
        (t code)))

(defun unfold-ascii-codes (code)
  "Return all ASCII character codes that fold to CODE."
  (declare (type fixnum code))
  (cond ((<= 97 code 122) (list (- code 32) code))
        ((<= 65 code 90)  (list code (+ code 32)))
        ((< code 128)     (list code))
        (t nil)))

;;; Charsets

(defstruct (re-charset (:conc-name cs-)
                       (:copier nil))
  (lo 0 :type (unsigned-byte 64))       ; characters 0..63
  (hi 0 :type (unsigned-byte 64))       ; characters 64..127
  ;; sorted non-overlapping (FIRST . LAST) pairs for codes >= 128
  (ranges (make-array 0 :element-type 'fixnum) :type fixnum-vector)
  (class-mask 0 :type fixnum)
  (negated nil :type boolean)
  ;; Precomputed SIMD skip acceleration for skip-charset:
  ;; NIL, :BYTE (1 stop byte), :LUT (negated ASCII set), or :LUT-OR-NONASCII (positive ASCII set)
  (skip-kind nil)
  (skip-byte 0 :type (unsigned-byte 8))
  (skip-lut-wide nil :type (or null (simple-array (unsigned-byte 8) (128)))))

;;; Prefilters

(defstruct (re-prefilter (:conc-name pf-)
                         (:copier nil))
  ;; :none, :bol, :byte, :bytes2, :bytes4, :literal, :lead-cs-literal, :ascii-lut, or :teddy
  (kind :none)
  (offset 0 :type fixnum)
  ;; UB8-VECTOR for :literal / :lead-cs-literal / :byte / :bytes2 / :bytes4, or simple-vector for :teddy
  (lit nil)
  (rare-a 0 :type fixnum)
  (rare-b 0 :type fixnum)
  (lead-lo 0 :type (unsigned-byte 64))
  (lead-hi 0 :type (unsigned-byte 64))
  (lead-min 0 :type fixnum)
  (lut-lo nil)
  (lut-hi nil)
  (lut-wide nil)
  ;; Teddy multi-literal nibble tables (128 bytes each: lo x4, hi x4)
  (teddy-wide0 nil :type (or null (simple-array (unsigned-byte 8) (128))))
  (teddy-wide1 nil :type (or null (simple-array (unsigned-byte 8) (128))))
  (teddy-min-len 0 :type fixnum)
  (case-fold nil :type boolean))

;;; Compiled patterns

(defstruct (compiled-regexp (:conc-name re-)
                            (:copier nil))
  (pattern "" :type string)
  (dialect :bre :type (member :bre :ere))
  (case-fold nil :type boolean)
  (posix nil :type boolean)
  (utf8 t :type boolean)
  (line-delim 10 :type (unsigned-byte 8))
  (multiline nil :type boolean)
  (ops (make-array 0 :element-type '(unsigned-byte 32))
   :type u32-vector)
  ;; UB8-VECTORs for `exactn', `re-charset's for `charset'/`skip-charset'
  (consts (vector) :type simple-vector)
  (group-count 0 :type fixnum)
  (counter-count 0 :type fixnum)
  ;; a :literal prefilter for a string that is somewhere in every match, or nil
  (required nil :type (or null re-prefilter))
  (fastmap-lo 0 :type (unsigned-byte 64))
  (fastmap-hi 0 :type (unsigned-byte 64))
  (fastmap-non-ascii t :type boolean)
  (can-be-null t :type boolean)
  (prefilter (make-re-prefilter) :type re-prefilter)
  (ast nil)
  (jit-sap nil :type (or null sb-sys:system-area-pointer))
  (jit-size 0 :type fixnum)
  (jit-pf-sap nil :type (or null sb-sys:system-area-pointer))
  (jit-pf-skip 0 :type fixnum))

;; Precomputed 128-byte stop nibble LUTs for skip-syntax (\w, \W, \s, \S)
(defvar *word-stop-lut-wide* nil)
(defvar *notword-stop-lut-wide* nil)
(defvar *space-stop-lut-wide* nil)
(defvar *notspace-stop-lut-wide* nil)

(defmethod print-object ((regexp compiled-regexp) stream)
  (print-unreadable-object (regexp stream :type t)
    (format stream "~S (~(~A~))~@[ case-fold~]~@[ posix~]"
            (re-pattern regexp) (re-dialect regexp)
            (re-case-fold regexp) (re-posix regexp))))

;;; Thread-safe compiled pattern cache

(defconstant +regexp-cache-size+ 32)

(defstruct (cached-regexp (:conc-name rc-)
                          (:constructor make-cached-regexp
                              (pattern dialect case-fold posix utf8 line-delim multiline regexp))
                          (:copier nil))
  pattern
  (dialect :bre :type (member :bre :ere))
  (case-fold nil :type boolean)
  (posix nil :type boolean)
  (utf8 t :type boolean)
  (line-delim 10 :type fixnum)
  (multiline nil :type boolean)
  regexp)

(defvar *regexp-cache* (make-array +regexp-cache-size+ :initial-element nil)
  "Recently compiled regexps, most recent first.")

(defvar *regexp-cache-lock* (sb-thread:make-mutex :name "sed-regexp-cache"))

(declaim (inline cache-push-front cached-regexp-matches-p))
(defun cache-push-front (cache entry index)
  (declare (type simple-vector cache)
           (type fixnum index))
  (loop for k of-type fixnum from index above 0
        do (setf (svref cache k) (svref cache (1- k))))
  (setf (svref cache 0) entry))

(defun cached-regexp-matches-p (entry pattern dialect case-fold posix utf8 line-delim multiline)
  (and (eq (rc-dialect entry) dialect)
       (eq (rc-case-fold entry) case-fold)
       (eq (rc-posix entry) posix)
       (eq (rc-utf8 entry) utf8)
       (= (the fixnum (rc-line-delim entry)) (the fixnum line-delim))
       (eq (rc-multiline entry) multiline)
       (string= (the string (rc-pattern entry)) (the string pattern))))

(defun find-cached-regexp (cache pattern dialect case-fold posix utf8 line-delim multiline)
  (declare (type simple-vector cache))
  (loop for i of-type fixnum below +regexp-cache-size+
        for entry = (svref cache i)
        while entry
        when (cached-regexp-matches-p entry pattern dialect case-fold posix utf8 line-delim multiline)
          do (cache-push-front cache entry i)
             (return entry)))

(defun add-cached-regexp (cache pattern dialect case-fold posix utf8 line-delim multiline)
  (let ((entry (make-cached-regexp
                (copy-seq pattern) dialect case-fold posix utf8 line-delim multiline
                (compile-regexp pattern :dialect dialect :case-fold case-fold
                                        :posix posix :utf8 utf8
                                        :line-delim line-delim
                                        :multiline multiline))))
    (cache-push-front cache entry (1- +regexp-cache-size+))
    entry))

(defun cached-compile-regexp (pattern &key (dialect :bre) case-fold posix
                                           (utf8 t) (line-delim 10) multiline)
  "Return a compiled regexp for PATTERN, reusing a cached compilation when possible."
  (let ((case-fold (and case-fold t))
        (posix (and posix t))
        (utf8 (and utf8 t))
        (multiline (and multiline t))
        (cache *regexp-cache*))
    (sb-thread:with-mutex (*regexp-cache-lock*)
      (rc-regexp
       (or (find-cached-regexp cache pattern dialect case-fold posix utf8 line-delim multiline)
           (add-cached-regexp cache pattern dialect case-fold posix utf8 line-delim multiline))))))

;;; regex.cl ends here

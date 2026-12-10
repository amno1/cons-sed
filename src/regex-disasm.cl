;;; regex-disasm.cl --- compiled sed regexps, as text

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

;;; Code:

(in-package :sed.api)

(declaim (inline word-offset-target))
(defun word-offset-target (ops at n)
  (+ at (re-signed-32 (aref ops (+ at n)))))

(defun instruction-operands (ops consts at)
  (let* ((word (aref ops at))
         (op (re-word-op word))
         (operand (re-word-operand word)))
    (cond ((eql op +re-counter-loop+)
           (list operand
                 (re-signed-32 (aref ops (+ at 1)))
                 (re-signed-32 (aref ops (+ at 2)))
                 (word-offset-target ops at 3)))
          ((eql op +re-counter-next+)
           (list operand (word-offset-target ops at 1)))
          (t
           (ecase (svref *re-opcode-kinds* op)
             (:none nil)
             (:number (list operand))
             (:const (list (svref consts operand)))
             (:jump (list (+ at operand))))))))

(defun regexp-instructions (regexp)
  (loop with ops = (re-ops regexp)
        with consts = (re-consts regexp)
        with at = 0
        while (< at (length ops))
        for op = (re-word-op (aref ops at))
        collect (list* at
                       (svref *re-opcode-names* op)
                       (instruction-operands ops consts at))
        do (incf at (1+ (svref *re-opcode-extras* op)))))

;;; Charsets

(defun write-charset-char (code out)
  (if (<= 32 code 126)
      (write-char (code-char code) out)
      (let ((ch (and (>= code 128) (code-char code))))
        (if ch
            (write-char ch out)
            (format out "\\x~X" code)))))

(defun write-charset-range (first last out)
  (write-charset-char first out)
  (when (> last (1+ first))
    (write-char #\- out))
  (when (> last first)
    (write-charset-char last out)))

(defun ascii-run-end (charset first)
  (loop for code from first below 127
        while (charset-ascii-bit-p charset (1+ code))
        finally (return code)))

(defun write-charset-ascii (charset out)
  (loop with code = 0
        while (< code 128)
        do (if (charset-ascii-bit-p charset code)
               (let ((last (ascii-run-end charset code)))
                 (write-charset-range code last out)
                 (setf code (1+ last)))
               (incf code))))

(defun write-charset-non-ascii (charset out)
  (loop with ranges = (cs-ranges charset)
        for i from 0 below (length ranges) by 2
        for first = (aref ranges i)
        for last = (aref ranges (1+ i))
        do (write-charset-char first out)
           (unless (= first last)
             (write-char #\- out)
             (write-charset-char last out))))

(defun write-charset-classes (charset out)
  (loop for (name . bit) in *char-class-names*
        when (logbitp bit (cs-class-mask charset))
          do (format out "[:~A:]" name)))

(defun describe-charset (charset)
  (with-output-to-string (out)
    (write-char #\[ out)
    (when (cs-negated charset)
      (write-char #\^ out))
    (write-charset-ascii charset out)
    (write-charset-non-ascii charset out)
    (write-charset-classes charset out)
    (write-char #\] out)))

;;; Whole compiled regexp

(defun describe-literal (literal)
  (prin1-to-string
   (etypecase literal
     (string literal)
     (ub8-vector (or (ignore-errors (sb-ext:octets-to-string literal :external-format :utf-8))
                     (map 'string #'code-char literal)))
     (simple-vector (map 'list #'describe-literal literal)))))

(defun describe-operand (operand)
  (typecase operand
    (re-charset (describe-charset operand))
    ((or string ub8-vector) (describe-literal operand))
    (t operand)))

(defun print-regexp-header (regexp stream)
  (format stream "~&Regexp ~S (~(~A~))~@[ (case fold)~]~@[ (posix)~]~%"
          (re-pattern regexp) (re-dialect regexp)
          (re-case-fold regexp) (re-posix regexp))
  (format stream "  ~D group~:P, ~D counter~:P, ~D constant~:P, ~D word~:P~%"
          (re-group-count regexp) (re-counter-count regexp)
          (length (re-consts regexp)) (length (re-ops regexp))))

(defun print-instructions (regexp stream)
  (loop for (address name . operands) in (regexp-instructions regexp)
        do (format stream "~&~5,'0D  ~A~{ ~A~}~%"
                   address name (mapcar #'describe-operand operands))))

(declaim (inline describe-fastmap))
(defun describe-fastmap (regexp)
  (let ((set (logior (re-fastmap-lo regexp)
                     (ash (re-fastmap-hi regexp) 64))))
    (with-output-to-string (out)
      (loop for code below 128
            when (logbitp code set)
              do (if (<= 33 code 126)
                     (write-char (code-char code) out)
                     (format out "\\x~X" code))))))

(defun print-fastmap (regexp stream)
  (format stream "  first: ~A~@[ and others~]~@[, can match nothing~]~%"
          (describe-fastmap regexp)
          (re-fastmap-non-ascii regexp)
          (re-can-be-null regexp)))

(defun print-prefilter (prefilter stream)
  (let ((kind (pf-kind prefilter)))
    (format stream "  prefilter: ~(~A~)" kind)
    (when (pf-lit prefilter)
      (format stream " ~A" (describe-literal (pf-lit prefilter))))
    (when (member kind '(:literal :byte :bytes2 :bytes4 :teddy))
      (format stream " at ~D" (pf-offset prefilter)))
    (when (eq kind :literal)
      (format stream ", rare ~D and ~D" (pf-rare-a prefilter) (pf-rare-b prefilter)))
    (terpri stream)))

(defun disassemble-regexp (regexp &optional (stream *standard-output*))
  "Print the bytecode, fastmap, and prefilter of REGEXP."
  (print-regexp-header regexp stream)
  (print-instructions regexp stream)
  (print-fastmap regexp stream)
  (print-prefilter (re-prefilter regexp) stream)
  regexp)

;;; regex-disasm.cl ends here

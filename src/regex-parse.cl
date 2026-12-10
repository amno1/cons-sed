;;; regex-parse.cl --- BRE/ERE regexp parser for sed, to an AST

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

;; Parses POSIX/GNU sed BRE and ERE regular expressions into an AST:
;;
;;   (:char CODE)  (:any)  (:set CHARSET)  (:syntax CLASS)  (:not-syntax CLASS)
;;   (:assert KIND)  (:backref N)  (:empty)
;;   (:group N BODY)  (:seq NODE...)  (:alt NODE...)
;;   (:repeat BODY MIN MAX GREEDY STYLE)
;;
;; where MAX is -1 for unbounded, STYLE is :simple (*, +, ?) or :interval ({m,n}),
;; and assertions are :bol :eol :bos :eos :wordbound :notwordbound :wordbeg :wordend.

;;; Code:

(in-package :sed.api)

(defconstant +re-dup-max+ #xffff
  "The largest repetition count that interval quantifiers accept.")

(defconstant +re-max-regnum+ 255
  "The highest group number whose match is recorded.")

(defun re-error (message)
  "Signal an `invalid-regexp' error with MESSAGE."
  (error 'invalid-regexp :message message))

(defun pattern-codes (pattern &optional (utf8-p t))
  "Return the character codes of PATTERN (string or UB8-VECTOR) as a simple-vector."
  (etypecase pattern
    (string
     (let ((codes (make-array (length pattern))))
       (dotimes (i (length pattern) codes)
         (setf (svref codes i) (char-code (char pattern i))))))
    (ub8-vector
     (if utf8-p
         (sb-sys:with-pinned-objects (pattern)
           (let ((sap (sb-sys:vector-sap pattern))
                 (len (length pattern))
                 (pos 0)
                 (out nil))
             (loop while (< pos len)
                   do (multiple-value-bind (cp next) (utf8-decode-sap sap pos len)
                        (push cp out)
                        (setf pos next)))
             (coerce (nreverse out) 'simple-vector)))
         (let ((codes (make-array (length pattern))))
           (dotimes (i (length pattern) codes)
             (setf (svref codes i) (aref pattern i))))))))

(defun normalize-ranges (ranges)
  "Return RANGES as a sorted vector of pairs, with overlapping ranges merged.
RANGES is a list of conses (FIRST . LAST) of character codes."
  (let ((sorted (sort (copy-list ranges) #'< :key #'car))
        (merged '()))
    (dolist (range sorted)
      (if (and merged (<= (car range) (1+ (cdr (first merged)))))
          (setf (cdr (first merged)) (max (cdr (first merged)) (cdr range)))
          (push (cons (car range) (cdr range)) merged)))
    (let ((vector (make-array (* 2 (length merged)) :element-type 'fixnum))
          (i 0))
      (dolist (range (nreverse merged) vector)
        (setf (aref vector i) (car range)
              (aref vector (1+ i)) (cdr range))
        (incf i 2)))))

;;; Parser state

(defstruct (re-parser (:conc-name rp-)
                      (:constructor make-re-parser
                          (pattern end dialect case-fold posix utf8))
                      (:copier nil))
  (pattern #() :type simple-vector)
  (pos 0 :type fixnum)
  (end 0 :type fixnum)
  (dialect :bre :type (member :bre :ere))
  (case-fold nil :type boolean)
  (posix nil :type boolean)
  (utf8 t :type boolean)
  (group-count 0 :type fixnum)
  (nodes '())
  (alternatives '())
  (repeatable nil)
  (empty nil)
  (open-groups '()))                    ; (REGNUM NODES ALTERNATIVES), innermost first

(declaim (inline rp-ref rp-at-end-p rp-fetch rp-skip rp-ere-p))
(defun rp-ere-p (parser)
  (eq (rp-dialect parser) :ere))

(defun rp-ref (parser i)
  "Return the character code at index I of the pattern, or 0 outside it."
  (if (< -1 i (rp-end parser))
      (svref (rp-pattern parser) i)
      0))

(defun rp-at-end-p (parser)
  (= (rp-pos parser) (rp-end parser)))

(defun rp-fetch (parser)
  (when (rp-at-end-p parser)
    (re-error "Premature end of regular expression"))
  (prog1 (svref (rp-pattern parser) (rp-pos parser))
    (incf (rp-pos parser))))

(defun rp-skip (parser)
  (incf (rp-pos parser)))

;;; AST construction

(declaim (inline rp-add rp-literal rp-start-alternative rp-alternative rp-group-open-p))
(defun rp-add (parser node &optional (repeatable t))
  (push node (rp-nodes parser))
  (setf (rp-repeatable parser) repeatable
        (rp-empty parser) nil))

(defun rp-literal (parser code)
  (rp-add parser (list :char code)))

(defun rp-start-alternative (parser)
  (setf (rp-nodes parser) '()
        (rp-repeatable parser) nil
        (rp-empty parser) nil))

(defun rp-alternative (parser)
  (cons :seq (reverse (rp-nodes parser))))

(defun rp-finish-alternatives (parser)
  (let ((all (reverse (cons (rp-alternative parser) (rp-alternatives parser)))))
    (if (rest all)
        (cons :alt all)
        (first all))))

(defun rp-alternation (parser)
  (push (rp-alternative parser) (rp-alternatives parser))
  (rp-start-alternative parser))

(defun rp-group-open-p (parser regnum)
  (loop for frame in (rp-open-groups parser)
        thereis (= (first frame) regnum)))

;;; Anchors (^ and $)

(defun odd-backslashes-before-p (parser at)
  (let ((start at))
    (loop while (and (> at 0) (= (rp-ref parser (1- at)) 92))
          do (decf at))
    (oddp (- start at))))

(declaim (inline at-line-start-p at-line-end-p parse-caret parse-dollar))
(defun at-line-start-p (parser)
  "Return true if the ^ just read begins a group or an alternative in BRE."
  (let ((before (- (rp-pos parser) 2)))
    (and (>= before 0)
         (or (= (rp-ref parser before) 40)               ; \(
             (and (not (rp-posix parser))
                  (= (rp-ref parser before) 124)))       ; \|
         (odd-backslashes-before-p parser before))))

(defun at-line-end-p (parser)
  "Return true if the $ just read ends a group or an alternative in BRE."
  (let ((pos (rp-pos parser)))
    (and (= (rp-ref parser pos) 92)                      ; \
         (< (1+ pos) (rp-end parser))
         (let ((next (rp-ref parser (1+ pos))))
           (or (= next 41)                               ; \)
               (and (not (rp-posix parser))
                    (= next 124)))))))                   ; \|

(defun parse-caret (parser)
  (if (or (rp-ere-p parser)
          (= (rp-pos parser) 1)
          (at-line-start-p parser))
      (rp-add parser (list :assert :bol) nil)
      (rp-literal parser 94)))

(defun parse-dollar (parser)
  (if (or (rp-ere-p parser)
          (rp-at-end-p parser)
          (at-line-end-p parser))
      (rp-add parser (list :assert :eol) (rp-ere-p parser))
      (rp-literal parser 36)))

;;; Postfix quantifiers (*, +, ?)

(defun parse-postfix (parser code)
  (unless (rp-repeatable parser)
    (if (rp-ere-p parser)
        (re-error "Invalid preceding regular expression")
        (return-from parse-postfix (rp-literal parser code))))
  (unless (rp-empty parser)
    (let ((zero (or (= code 42) (= code 63)))            ; * or ?
          (many (or (= code 42) (= code 43))))           ; * or +
      (setf (first (rp-nodes parser))
            (list :repeat (first (rp-nodes parser))
                  (if zero 0 1)
                  (if many -1 1)
                  t :simple)))))

;;; Bracket expressions

(defstruct (set-builder (:conc-name sb-set-)
                        (:constructor make-set-builder (case-fold utf8))
                        (:copier nil))
  (case-fold nil :type boolean)
  (utf8 t :type boolean)
  (lo 0 :type (unsigned-byte 64))
  (hi 0 :type (unsigned-byte 64))
  (ranges '())
  (class-mask 0 :type fixnum))

(declaim (inline set-translate set-bit))
(defun set-translate (set code)
  (fold-code code (sb-set-case-fold set) (sb-set-utf8 set)))

(defun set-bit (set code)
  (if (< code 64)
      (setf (sb-set-lo set) (logior (sb-set-lo set) (ash 1 code)))
      (setf (sb-set-hi set) (logior (sb-set-hi set) (ash 1 (- code 64))))))

(defun unmatched-bracket ()
  (re-error "Unmatched [ or [^"))

(defun set-add-non-ascii (set first last)
  (cond ((> first last))
        ((and (sb-set-case-fold set) (<= (- last first) 8192))
         (loop for code from first to last
               for folded = (set-translate set code)
               do (if (< folded 128)
                      (set-bit set folded)
                      (push (cons folded folded) (sb-set-ranges set)))))
        (t
         (push (cons first last) (sb-set-ranges set)))))

(defun set-add-range (set first last)
  (when (>= first 128)
    (return-from set-add-range (set-add-non-ascii set first last)))
  (let ((top (min 127 last)))
    (loop for code from first to top
          do (set-bit set (set-translate set code)))
    (set-add-non-ascii set (1+ top) last)))

(defun set-add-class (set class)
  (setf (sb-set-class-mask set) (logior (sb-set-class-mask set) (ash 1 class)))
  ;; Populate all 128 ASCII bits statically for every POSIX/word class.
  (let ((utf8 (sb-set-utf8 set)))
    (dotimes (code 128)
      (when (char-class-p code class utf8)
        (set-bit set code)
        (set-bit set (set-translate set code))))))

(defun class-name-end (parser start)
  "Return the index of :] ending a character class starting at START, or nil."
  (and (>= (- (rp-end parser) start) 4)
       (= (rp-ref parser start) 91)                     ; [
       (= (rp-ref parser (1+ start)) 58)                ; :
       (loop for k from (+ start 2) below (1- (rp-end parser))
             when (and (= (rp-ref parser k) 58) (= (rp-ref parser (1+ k)) 93))
               return k)))

(defun class-number (parser from to)
  (let ((name (make-string (- to from))))
    (dotimes (i (length name))
      (let ((c (rp-ref parser (+ from i))))
        (setf (char name i) (if (< c 128) (code-char c) #\?))))
    (or (cdr (assoc name *char-class-names* :test #'string=))
        (re-error "Invalid character class name"))))

(defun parse-set-class (parser set stop)
  (let ((class (class-number parser (+ (rp-pos parser) 2) stop)))
    (when (= (+ stop 2) (rp-end parser))
      (unmatched-bracket))
    (setf (rp-pos parser) (+ stop 2))
    (set-add-class set class)))

(defun parse-set-range (parser set start)
  (let ((pos (rp-pos parser))
        (stop start))
    (when (and (< pos (rp-end parser))
               (= (rp-ref parser pos) 45)               ; -
               (/= (rp-ref parser (1+ pos)) 93))        ; ]
      (rp-skip parser)
      (setf stop (rp-fetch parser))
      (when (> start stop)
        (re-error "Invalid range end")))
    (when (<= start stop)
      (set-add-range set start stop))))

(defun parse-set-item (parser set first-item)
  (when (rp-at-end-p parser)
    (unmatched-bracket))
  (let* ((item (rp-pos parser))
         (class-end (class-name-end parser item)))
    (if class-end
        (parse-set-class parser set class-end)
        (let ((code (rp-fetch parser)))
          (when (and (= code 93) (/= item first-item))
            (return-from parse-set-item nil))
          (parse-set-range parser set code)))
    t))

(defun parse-bracket (parser)
  (when (rp-at-end-p parser)
    (unmatched-bracket))
  (let ((negated (= (rp-ref parser (rp-pos parser)) 94)) ; ^
        (set (make-set-builder (rp-case-fold parser) (rp-utf8 parser))))
    (when negated
      (rp-skip parser))
    (loop with first-item = (rp-pos parser)
          while (parse-set-item parser set first-item))
    (rp-add
     parser
     (list :set (make-re-charset
                 :lo (sb-set-lo set)
                 :hi (sb-set-hi set)
                 :ranges (normalize-ranges (sb-set-ranges set))
                 :class-mask (sb-set-class-mask set)
                 :negated negated)))))

;;; Groups

(defun open-group (parser)
  (let ((regnum (incf (rp-group-count parser))))
    (push (list regnum (rp-nodes parser) (rp-alternatives parser))
          (rp-open-groups parser))
    (setf (rp-alternatives parser) '())
    (rp-start-alternative parser)))

(defun close-group (parser)
  (unless (rp-open-groups parser)
    (re-error "Unmatched ) or \\)"))
  (let ((body (rp-finish-alternatives parser)))
    (destructuring-bind (regnum nodes alternatives) (pop (rp-open-groups parser))
      (setf (rp-nodes parser) nodes
            (rp-alternatives parser) alternatives)
      (rp-add parser (list :group regnum body)))))

;;; Intervals: \{m,n\} (BRE) and {m,n} (ERE)

(declaim (inline fetch-in-interval))
(defun fetch-in-interval (parser)
  (when (rp-at-end-p parser)
    (re-error "Unmatched { or \\{"))
  (rp-fetch parser))

(defun read-interval-count (parser number)
  (loop for code = (fetch-in-interval parser)
        while (<= 48 code 57)
        do (when (< number 0)
             (setf number 0))
           (when (> number (floor (- +re-dup-max+ (- code 48)) 10))
             (re-error "Invalid content of \\{\\}"))
           (setf number (+ (* number 10) (- code 48)))
        finally (return (values number code))))

(defun read-interval (parser)
  (multiple-value-bind (lower code) (read-interval-count parser -1)
    (when (< lower 0)
      (re-error "Invalid content of \\{\\}"))
    (let ((upper lower))
      (when (= code 44)                                 ; ,
        (multiple-value-setq (upper code) (read-interval-count parser -1)))
      (when (and (>= upper 0) (< upper lower))
        (re-error "Invalid content of \\{\\}"))
      (if (rp-ere-p parser)
          (unless (= code 125)                          ; }
            (re-error "Invalid content of {}"))
          (progn
            (unless (= code 92)                         ; \
              (re-error "Invalid content of \\{\\}"))
            (when (rp-at-end-p parser)
              (re-error "Trailing backslash"))
            (unless (= (rp-fetch parser) 125)           ; }
              (re-error "Invalid content of \\{\\}"))))
      (values lower upper))))

(defun parse-interval (parser)
  (let ((start (rp-pos parser)))
    (multiple-value-bind (lower upper) (read-interval parser)
      (cond ((not (rp-repeatable parser))
             (if (rp-ere-p parser)
                 (re-error "Invalid preceding regular expression")
                 (progn
                   (setf (rp-pos parser) start)
                   (rp-literal parser 123))))
            ((rp-empty parser))
            ((= upper 0)
             (setf (first (rp-nodes parser)) (list :empty)
                   (rp-empty parser) t))
            ((= lower upper 1))
            (t
             (setf (first (rp-nodes parser))
                   (list :repeat (first (rp-nodes parser))
                         lower upper t :interval)))))))

;;; Backslash handling

(defun parse-backreference (parser reg)
  (when (or (> reg (rp-group-count parser))
            (< reg 1)
            (rp-group-open-p parser reg))
    (re-error "Invalid back reference"))
  (rp-add parser (list :backref reg)))

(defun parse-hex-escape (parser)
  "Parse 1 or 2 hex digits after \\x; if none follow, treat as literal 'x'."
  (let ((pos (rp-pos parser))
        (end (rp-end parser)))
    (flet ((hex-val (c)
             (cond ((<= 48 c 57) (- c 48))
                   ((<= 65 c 70) (- c 55))
                   ((<= 97 c 102) (- c 87))
                   (t nil))))
      (let ((d0 (and (< pos end) (hex-val (rp-ref parser pos)))))
        (unless d0
          (return-from parse-hex-escape (rp-literal parser 120)))
        (rp-skip parser)
        (let ((d1 (and (< (rp-pos parser) end)
                       (hex-val (rp-ref parser (rp-pos parser))))))
          (when d1
            (rp-skip parser))
          (rp-literal parser (if d1 (+ (ash d0 4) d1) d0)))))))

(defun parse-backslash (parser)
  (when (rp-at-end-p parser)
    (re-error "Trailing backslash"))
  (let ((code (rp-fetch parser))
        (ere (rp-ere-p parser))
        (posix (rp-posix parser)))
    (case code
      ;; Escaped characters that are literal in ERE and operators in BRE
      (40 (if ere (rp-literal parser 40) (open-group parser)))            ; (
      (41 (if ere (rp-literal parser 41) (close-group parser)))           ; )
      (123 (if ere (rp-literal parser 123) (parse-interval parser)))      ; {
      (124 (if (or ere posix) (rp-literal parser 124) (rp-alternation parser))) ; |
      (43 (if (or ere posix) (rp-literal parser 43) (parse-postfix parser 43))) ; +
      (63 (if (or ere posix) (rp-literal parser 63) (parse-postfix parser 63))) ; ?
      ;; Standard sed escapes
      (110 (rp-literal parser 10))                                        ; \n
      (116 (rp-literal parser 9))                                         ; \t
      ;; GNU sed extensions (disabled under --posix)
      (120 (if posix (rp-literal parser 120) (parse-hex-escape parser)))  ; \xHH
      (115 (if posix                                                      ; \s
               (rp-literal parser 115)
               (rp-add parser (list :syntax +swhitespace+))))
      (83 (if posix                                                       ; \S
              (rp-literal parser 83)
              (rp-add parser (list :not-syntax +swhitespace+))))
      (119 (if posix                                                      ; \w
               (rp-literal parser 119)
               (rp-add parser (list :syntax +sword+))))
      (87 (if posix                                                       ; \W
              (rp-literal parser 87)
              (rp-add parser (list :not-syntax +sword+))))
      (60 (if posix                                                       ; \<
              (rp-literal parser 60)
              (rp-add parser (list :assert :wordbeg))))
      (62 (if posix                                                       ; \>
              (rp-literal parser 62)
              (rp-add parser (list :assert :wordend))))
      (98 (if posix                                                       ; \b
              (rp-literal parser 98)
              (rp-add parser (list :assert :wordbound))))
      (66 (if posix                                                       ; \B
              (rp-literal parser 66)
              (rp-add parser (list :assert :notwordbound))))
      (96 (if posix                                                       ; \`
              (rp-literal parser 96)
              (rp-add parser (list :assert :bos) nil)))
      (39 (if posix                                                       ; \'
              (rp-literal parser 39)
              (rp-add parser (list :assert :eos))))
      ;; Backreferences \1..\9 (valid in both BRE and GNU ERE)
      ((49 50 51 52 53 54 55 56 57)
       (parse-backreference parser (- code 48)))
      (t (rp-literal parser code)))))

;;; Main parse loop

(declaim (inline parse-next))
(defun parse-next (parser)
  (let ((code (rp-fetch parser))
        (ere (rp-ere-p parser)))
    (case code
      (94 (parse-caret parser))                         ; ^
      (36 (parse-dollar parser))                        ; $
      (42 (parse-postfix parser 42))                    ; *
      (43 (if ere (parse-postfix parser 43) (rp-literal parser 43)))    ; +
      (63 (if ere (parse-postfix parser 63) (rp-literal parser 63)))    ; ?
      (40 (if ere (open-group parser) (rp-literal parser 40)))          ; (
      (41 (if ere (close-group parser) (rp-literal parser 41)))         ; )
      (124 (if ere (rp-alternation parser) (rp-literal parser 124)))    ; |
      (123 (if ere (parse-interval parser) (rp-literal parser 123)))    ; {
      (46 (rp-add parser (list :any)))                  ; .
      (91 (parse-bracket parser))                       ; [
      (92 (parse-backslash parser))                     ; \
      (t (rp-literal parser code)))))

(defun parse-regexp (pattern &key (dialect :bre) case-fold posix (utf8 t))
  "Parse PATTERN (vector of character codes) and return (VALUES AST GROUP-COUNT)."
  (loop with parser = (make-re-parser pattern (length pattern)
                                      dialect case-fold posix utf8)
        until (rp-at-end-p parser)
        do (parse-next parser)
        finally (when (rp-open-groups parser)
                  (re-error "Unmatched ( or \\("))
                (return (values (rp-finish-alternatives parser)
                                (rp-group-count parser)))))

;;; regex-parse.cl ends here

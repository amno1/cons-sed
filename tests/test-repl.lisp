;;; test-repl.lisp
;;; Copyright (C) 2026  Arthur Miller

;;; Checks SED, the command as a function, and SED-STRING.
;;;
;;;   sbcl --script tests/test-repl.lisp     from the directory sed/

(require :asdf)
(push (make-pathname :directory (butlast (pathname-directory *load-truename*))
                     :name nil :type nil)
      asdf:*central-registry*)
(let ((*compile-verbose* nil)
      (*load-verbose* nil)
      (*error-output* (make-broadcast-stream)))
  (asdf:load-system "cons-sed"))

(defvar *checks* 0)
(defvar *failed* 0)

(defun check (what got wanted)
  (incf *checks*)
  (unless (equal got wanted)
    (incf *failed*)
    (format t "FAIL ~a: ~s, wanted ~s~%" what got wanted)))

(defun lines (&rest lines)
  (format nil "~{~a~%~}" lines))

(defvar *one* (namestring (merge-pathnames "repl-one.tmp" *load-truename*)))
(defvar *two* (namestring (merge-pathnames "repl-two.tmp" *load-truename*)))

(defun written (script files &rest arguments)
  "What SED returns and writes."
  (let (status)
    (let ((text (with-output-to-string (s)
                  (setf status (apply #'sed:sed script files
                                      (append arguments (list :stream s)))))))
      (list status text))))

(defun put (name text)
  (with-open-file (s name :direction :output :if-exists :supersede
                          :external-format :utf-8)
    (write-string text s)))

(defun get-text (name)
  (with-open-file (s name :external-format :utf-8)
    (let ((text (make-string (file-length s))))
      (subseq text 0 (read-sequence text s)))))

(check "sed-string" (sed.api:sed-string "s/l/L/g" (lines "hello"))
       (lines "heLLo"))
(unwind-protect
     (progn
       (put *one* (lines "hello" "world" "x"))
       (put *two* (lines "again"))
       (check "substitute" (written "s/l/L/g" *one*)
              (list 0 (lines "heLLo" "worLd" "x")))
       (check "quiet" (written "2p" *one* :quiet t) (list 0 (lines "world")))
       (check "expressions" (written nil *one* :expression '("s/o/0/" "2d"))
              (list 0 (lines "hell0" "x")))
       (check "script and expression"
              (written "s/o/0/" *one* :expression "2d")
              (list 0 (lines "hell0" "x")))
       (check "extended" (written "s/(l+)/<\\1>/" *one* :regexp-extended t)
              (list 0 (lines "he<ll>o" "wor<l>d" "x")))
       (check "file name from the Lisp default directory"
              (let ((*default-pathname-defaults*
                      (make-pathname :name nil :type nil :defaults *one*)))
                (written "1q" (file-namestring *one*)))
              (list 0 (lines "hello")))
       (check "two files, one stream" (written "$p" (list *one* *two*)
                                               :quiet t)
              (list 0 (lines "again")))
       (check "separate" (written "$p" (list *one* *two*)
                                  :quiet t :separate t)
              (list 0 (lines "x" "again")))
       (check "script file"
              (progn (put *two* (lines "1d"))
                     (written nil *one* :file *two*))
              (list 0 (lines "world" "x")))
       (check "in place, with a backup"
              (list (first (written "s/x/y/" *one* :in-place ".bak"))
                    (get-text *one*)
                    (get-text (concatenate 'string *one* ".bak")))
              (list 0 (lines "hello" "world" "y")
                    (lines "hello" "world" "x")))
       (check "bad script"
              (let ((*error-output* (make-broadcast-stream)))
                (first (written "s/x" *one*)))
              1)
       (check "no file"
              (let ((*error-output* (make-broadcast-stream)))
                (first (written "p" "/nonexistent")))
              2)
       (check "no script"
              (handler-case (written nil *one*)
                (conslib.common:usage-error () :usage))
              :usage))
  (dolist (name (list *one* *two* (concatenate 'string *one* ".bak")))
    (when (probe-file name) (delete-file name))))

(let ((text (lines (format nil "caf~a ~a~a~a abc123 ~a_x 9," (code-char 233)
                           (code-char 26085) (code-char 26412)
                           (code-char 35486) (code-char 252)))))
  ;; Sets of character classes in UTF-8 have their own kernel.
  (flet ((same (script wanted)
           (check script (sed.api:sed-string script text) (lines wanted))))
    (same "s/[[:alpha:]]\\+/<&>/g"
          (format nil "<caf~a> <~a~a~a> <abc>123 <~a>_<x> 9,"
                  (code-char 233) (code-char 26085) (code-char 26412)
                  (code-char 35486) (code-char 252)))
    (same "s/[^[:alpha:]]\\+/_/g"
          (format nil "caf~a_~a~a~a_abc_~a_x_"
                  (code-char 233) (code-char 26085) (code-char 26412)
                  (code-char 35486) (code-char 252)))))

(format t "~d checks, ~d failed~%" *checks* *failed*)
(sb-ext:exit :code (if (zerop *failed*) 0 1))

;;; test-repl.lisp ends here

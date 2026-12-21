;;; repl.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; SED, the command as a function: the keywords are the long options of the
;;; command, and the output goes to a Lisp stream.

;;; Code:

(in-package :sed.driver)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline %items))
(defun %items (x)
  "X as a list."
  (if (listp x) x (list x)))

(declaim (inline %text))
(defun %text (x)
  "The string for the value X of an option."
  ;; X is of any type.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (princ-to-string x))

(defun %resolve-name (name)
  "The file NAME as the operating system should open it.  A relative name
is taken from *DEFAULT-PATHNAME-DEFAULTS*, as Lisp does, since a REPL may
run in another directory than the process.  \"-\" and other things than
strings stay as they are."
  (if (and (stringp name) (plusp (length name)) (string/= name "-"))
      (sb-ext:native-namestring
       (merge-pathnames (sb-ext:parse-native-namestring name)))
      name))

(defun sed:sed (script files &key binary regexp-extended debug expression file
                              follow-symlinks in-place line-length null-data
                              quiet posix sandbox separate unbuffered
                              (stream *standard-output*))
  "Run the sed SCRIPT on FILES, as the command does, and write the result to
STREAM.  Return the exit status, and report errors on the error output.

SCRIPT is a string, or NIL when EXPRESSION or FILE gives the script.  Those
may be lists, and are a script each, SCRIPT first.  FILES is a file name or a
list of them, and NIL stands for standard input.  The keywords are the long
options of the command without the dashes: a flag takes true and an option
that has an argument takes it.  IN-PLACE is true, or the suffix of the backup
files.  A usage error is a USAGE-ERROR."
  (let ((config (make-sed-config))
        (scripts nil))
    (let ((*signal-usage-errors* t))
      (flet ((apply-option (key value)
               (setf scripts (%apply-option config key value scripts))))
        (macrolet ((flag (var key)
                     `(when ,var (apply-option ,key nil))))
          (flag binary #\b)
          (flag regexp-extended #\E)
          (flag debug :debug)
          (flag follow-symlinks :follow-symlinks)
          (flag null-data #\z)
          (flag quiet #\n)
          (flag posix :posix)
          (flag sandbox :sandbox)
          (flag separate #\s)
          (flag unbuffered #\u))
        (when in-place
          (apply-option #\i (unless (eq in-place t) (%text in-place))))
        (when line-length
          (apply-option #\l (%text line-length)))
        (dolist (text (append (and script (%items script))
                              (%items expression)))
          (apply-option #\e text))
        (dolist (name (%items file))
          (apply-option #\f (%resolve-name name)))))
    (unless scripts
      (let ((*signal-usage-errors* t))
        (usage-failure "no script given")))
    (setf (sed-config-scripts config) (nreverse scripts)
          (sed-config-files config) (mapcar #'%resolve-name (%items files)))
    (call-with-output-fd stream
                         (lambda (fd)
                           (let ((*program-name* "sed"))
                             (run config :out-fd fd)))
                         (remove-if-not #'stringp (sed-config-files config)))))

;;; repl.cl ends here

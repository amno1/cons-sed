;;; options.cl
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

;;; Taking in the options: what each one asks for.  The command line itself
;;; is in cli-options.cl, which only the command needs.

;;; Code:

(in-package :sed.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %parse-line-length (value)
  "Parse VALUE for -l/--line-length, returning a non-negative fixnum.
Matches GNU sed's atoi(optarg) behavior (non-positive or non-numeric -> 0)."
  ;; Parsed integer may exceed fixnum before clamping.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (parse-integer value :junk-allowed t)))
    (if (and n (plusp n))
        (min n most-positive-fixnum)
        0)))

(defun %apply-option (config key value scripts)
  "Apply option KEY (with optional VALUE) to CONFIG; return updated SCRIPTS."
  (case key
    (#\b
     (setf (sed-config-binary config) t))
    (#\n
     (setf (sed-config-quiet config) t))
    (:debug
     (setf (sed-config-debug config) t))
    (#\e
     (push (cons :expr value) scripts))
    (#\f
     (push (cons :file value) scripts))
    (:follow-symlinks
     (setf (sed-config-follow-symlinks config) t))
    (#\i
     (setf (sed-config-in-place config) t
           (sed-config-in-place-suffix config)
           (when (and value (plusp (length (the string value))))
             value)
           ;; GNU sed: -i implies -s.
           (sed-config-separate config) t))
    (#\l
     (setf (sed-config-line-length config) (%parse-line-length value)))
    (:posix
     (setf (sed-config-posix config) t))
    ((#\E #\r)
     (setf (sed-config-regexp-extended config) t))
    (#\s
     (setf (sed-config-separate config) t))
    (:sandbox
     (setf (sed-config-sandbox config) t))
    (#\u
     (setf (sed-config-unbuffered config) t))
    (#\z
     (setf (sed-config-null-data config) t)))
  scripts)

;;; options.cl ends here

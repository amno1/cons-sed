;;; common.cl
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

;;; Configuration, exit codes, shared types, conditions, and UTF-8 helpers
;;; for sed.

;;; Code:

(in-package :sed.api)

(declaim (optimize (speed 3) (safety 1)))


(declaim (ftype (function () (values fixnum &optional)) ncpus))

(defconstant +exit-bad-usage+ 1
  "Exit status for invalid command syntax, regex, or CLI usage.")

(defconstant +exit-bad-input+ 2
  "Exit status when one or more input files could not be opened.")

(defconstant +exit-fatal+ 4
  "Exit status on I/O or fatal runtime errors.")

(defconstant +parallel-min-size+ (* 4 1024 1024)
  "Minimum regular-file byte size before dispatching parallel workers.")

(defvar *invocation-name* "sed"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(define-condition sed-script-error (error)
  ((message :initarg :message
            :initform "invalid command"
            :reader sed-script-error-message)
   (location :initarg :location
             :initform nil
             :accessor sed-script-error-location
             :documentation "Where in the script, like GNU sed says it.")
   (status :initarg :status
           :initform 1
           :reader sed-script-error-status
           :documentation "Exit status for the error."))
  (:report (lambda (c s)
             (let ((where (sed-script-error-location c)))
               (when where
                 (format s "~a: " where))
               (write-string (sed-script-error-message c) s)))))

(defstruct (sed-config (:copier nil))
  "Configuration for a sed invocation."
  (action :sed :type (member :sed :help :version))
  (quiet nil :type boolean)               ; -n, --quiet, --silent
  (debug nil :type boolean)               ; --debug
  (scripts nil :type list)                ; ordered (:expr . str) / (:file . path)
  (follow-symlinks nil :type boolean)     ; --follow-symlinks
  (in-place nil :type boolean)            ; -i, --in-place
  (in-place-suffix nil :type (or null string))
  (line-length 70 :type (integer 0 #.most-positive-fixnum)) ; -l, --line-length
  (posix nil :type boolean)               ; --posix
  (binary nil :type boolean)              ; -b, --binary
  (regexp-extended nil :type boolean)     ; -E, -r, --regexp-extended
  (separate nil :type boolean)            ; -s, --separate (implied by -i)
  (sandbox nil :type boolean)             ; --sandbox
  (unbuffered nil :type boolean)          ; -u, --unbuffered
  (null-data nil :type boolean)           ; -z, --null-data, --zero-terminated
  (files nil :type list))                 ; input files (NIL means stdin)

;;; common.cl ends here

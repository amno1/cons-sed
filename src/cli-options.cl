;;; cli-options.cl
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

;;; Full GNU sed command-line option parsing:
;;;   -n / --quiet / --silent
;;;       --debug
;;;   -e / --expression=SCRIPT
;;;   -f / --file=SCRIPT-FILE
;;;       --follow-symlinks
;;;   -i[SUFFIX] / --in-place[=SUFFIX]
;;;   -l N / --line-length=N
;;;       --posix
;;;   -b / --binary
;;;   -E / -r / --regexp-extended
;;;   -s / --separate
;;;       --sandbox
;;;   -u / --unbuffered
;;;   -z / --null-data / --zero-terminated
;;;       --help / --version

;;; Code:

(in-package :sed)

(declaim (optimize (speed 3) (safety 1)))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("binary"          nil       #\b)
    ("regexp-extended" nil       #\r)
    ("debug"           nil       :debug)
    ("expression"      :required #\e)
    ("file"            :required #\f)
    ("follow-symlinks" nil       :follow-symlinks)
    ("in-place"        :optional #\i)
    ("line-length"     :required #\l)
    ("null-data"       nil       #\z)
    ("zero-terminated" nil       #\z)
    ("quiet"           nil       #\n)
    ("posix"           nil       :posix)
    ("silent"          nil       #\n)
    ("sandbox"         nil       :sandbox)
    ("separate"        nil       #\s)
    ("unbuffered"      nil       #\u)
    ("help"            nil       :help)
    ("version"         nil       :version)))

(declaim (type simple-string *short-options*))
(defparameter *short-options* "be:f:i::l:nrEsuz")

(defun print-help (&optional (stream *standard-output*))
  "Write GNU sed --help text to STREAM."
  (format stream "Usage: ~a [OPTION]... {script-only-if-no-other-script} [input-file]...

  -n, --quiet, --silent
                 suppress automatic printing of pattern space
      --debug
                 annotate program execution
  -e script, --expression=script
                 add the script to the commands to be executed
  -f script-file, --file=script-file
                 add the contents of script-file to the commands to be executed
  --follow-symlinks
                 follow symlinks when processing in place
  -i[SUFFIX], --in-place[=SUFFIX]
                 edit files in place (makes backup if SUFFIX supplied)
  -l N, --line-length=N
                 specify the desired line-wrap length for the 'l' command
  --posix
                 disable all GNU extensions.
  -E, -r, --regexp-extended
                 use extended regular expressions in the script
                 (for portability use POSIX -E).
  -s, --separate
                 consider files as separate rather than as a single,
                 continuous long stream.
      --sandbox
                 operate in sandbox mode (disable e/r/w commands).
  -u, --unbuffered
                 load minimal amounts of data from the input files and flush
                 the output buffers more often
  -z, --null-data
                 separate lines by NUL characters
      --help     display this help and exit
      --version  output version information and exit

If no -e, --expression, -f, or --file option is given, then the first
non-option argument is taken as the sed script to interpret.  All
remaining arguments are names of input files; if no input files are
specified, then the standard input is read.
~%~?" *invocation-name* *package-help-header* '("sed")))

(defun print-version (&optional (stream *standard-output*))
  "Write GNU sed --version text to STREAM."
  (print-version-info
   "sed"
   "Jay Fenlason, Tom Lord, Ken Pizzini,
Paolo Bonzini, Jim Meyering, and Assaf Gordon"
   stream))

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

(defun parse-cli-args (args)
  "Parse ARGS (the command line without argv[0]) into a SED-CONFIG.
Exits with +EXIT-BAD-USAGE+ on invalid options or missing script."
  (let* ((config (make-sed-config))
         (scripts nil)
         (operands
           (with-cli-args (args :long *long-options*
                                :short *short-options*
                                :prefix *invocation-name*
                                :diag-long-arg-p t
                                :fail #'usage-failure
                                :exit-code +exit-bad-usage+
                                :key key
                                :value value)
             ((:help :version)
              (setf (sed-config-action config) key)
              (return-from parse-cli-args config))
             (t
              (setf scripts (%apply-option config key value scripts))))))
    (cond
      (scripts
       (setf (sed-config-scripts config) (nreverse scripts)
             (sed-config-files config) operands))
      (operands
       (setf (sed-config-scripts config) (list (cons :expr (first operands)))
             (sed-config-files config) (rest operands)))
      (t
       (print-help *error-output*)
       (finish-output *error-output*)
       (sb-ext:exit :code +exit-bad-usage+ :abort t)))
    config))

;;; cli-options.cl ends here

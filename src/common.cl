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

(deftype ub8-vector () '(simple-array (unsigned-byte 8) (*)))
(deftype u32-vector () '(simple-array (unsigned-byte 32) (*)))
(deftype fixnum-vector () '(simple-array fixnum (*)))

(defconstant +exit-bad-usage+ 1
  "Exit status for invalid command syntax, regex, or CLI usage.")

(defconstant +exit-bad-input+ 2
  "Exit status when one or more input files could not be opened.")

(defconstant +exit-fatal+ 4
  "Exit status on I/O or fatal runtime errors.")

(defconstant +parallel-min-size+ (* 4 1024 1024)
  "Minimum regular-file byte size before dispatching parallel workers.")

(defconstant +posix-fadv-sequential+ 2)

(sb-alien:define-alien-routine ("madvise" %madvise) sb-alien:int
  (addr sb-sys:system-area-pointer)
  (len sb-alien:unsigned-long)
  (advice sb-alien:int))

(defconstant +madv-willneed+ 3)
(defconstant +madv-dontneed+ 4)
(defconstant +madv-hugepage+ 14)

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  #+linux
  (sb-alien:define-alien-routine ("copy_file_range" %copy-file-range) sb-alien:long
    (fd-in sb-alien:int)
    (off-in sb-sys:system-area-pointer)
    (fd-out sb-alien:int)
    (off-out sb-sys:system-area-pointer)
    (len sb-alien:unsigned-long)
    (flags sb-alien:unsigned-int))
  (sb-alien:define-alien-routine ("writev" %writev) sb-alien:long
    (fd sb-alien:int)
    (iov sb-sys:system-area-pointer)
    (iovcnt sb-alien:int)))

(defun %copy-fd-range (in-fd start out-fd len)
  "Copy LEN bytes from IN-FD at offset START to OUT-FD via copy_file_range(2).
Returns (VALUES COPIED-P ERRNO). When COPIED-P is NIL and ERRNO is NIL,
no bytes were copied and caller should fall back to userspace write(2)."
  (declare (type fixnum in-fd start out-fd len)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  #-linux
  (declare (ignore in-fd start out-fd len))
  #-linux
  (values nil nil)
  #+linux
  (when (<= len 0)
    (return-from %copy-fd-range (values t nil)))
  #+linux
  (let ((rem len)
        (copied 0))
    (declare (type fixnum rem copied))
    (sb-alien:with-alien ((off-buf (array (sb-alien:signed 64) 1)))
      (let ((off-sap (sb-alien:alien-sap off-buf)))
        (setf (sb-sys:signed-sap-ref-64 off-sap 0) start)
        (loop while (plusp rem)
              for n of-type fixnum = (%copy-file-range in-fd off-sap out-fd (null-sap) rem 0)
              do (cond
                   ((> n 0)
                    (incf copied n)
                    (decf rem n))
                   ((= n 0)
                    (return-from %copy-fd-range (values t nil)))
                   ((= (errno) sb-posix:eintr))
                   ((zerop copied)
                    (return-from %copy-fd-range (values nil nil)))
                   (t
                    (return-from %copy-fd-range (values t (errno)))))))
      (values t nil))))

(defun %full-writev (fd iov-sap count)
  "Write all COUNT 64-bit struct iovec entries at IOV-SAP to FD, handling
EINTR and partial writes. Returns NIL on success or ERRNO."
  (declare (type fixnum fd count)
           (type sb-sys:system-area-pointer iov-sap)
           (optimize (speed 3) (safety 0)))
  (let ((idx 0))
    (declare (type fixnum idx))
    (loop while (< idx count)
          do (let ((n (%writev fd (sb-sys:sap+ iov-sap (ash idx 4)) (- count idx))))
               (declare (type fixnum n))
               (cond
                 ((> n 0)
                  (let ((rem n))
                    (declare (type fixnum rem))
                    (loop while (and (plusp rem) (< idx count))
                          for off of-type fixnum = (ash idx 4)
                          for ilen of-type fixnum = (the fixnum (sb-sys:sap-ref-64 iov-sap (+ off 8)))
                          do (if (>= rem ilen)
                                 (progn
                                   (decf rem ilen)
                                   (incf idx))
                                 (let ((base (sb-sys:sap-ref-sap iov-sap off)))
                                   (setf (sb-sys:sap-ref-sap iov-sap off) (sb-sys:sap+ base rem)
                                         (sb-sys:sap-ref-64 iov-sap (+ off 8)) (- ilen rem)
                                         rem 0))))))
                 ((= n 0)
                  (return-from %full-writev sb-posix:eio))
                 ((/= (errno) sb-posix:eintr)
                  (return-from %full-writev (errno))))))
    nil))

(defvar *invocation-name* "sed"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(define-condition invalid-regexp (error)
  ((message :initarg :message
            :initform "Invalid regular expression"
            :reader invalid-regexp-message))
  (:report (lambda (c s) (write-string (invalid-regexp-message c) s))))

(define-condition sed-script-error (error)
  ((message :initarg :message
            :initform "invalid command"
            :reader sed-script-error-message))
  (:report (lambda (c s) (write-string (sed-script-error-message c) s))))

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

;;; UTF-8 encoding & decoding helpers

(defun code-to-utf8-bytes (code &optional (utf8-p t))
  "Return a list of (UNSIGNED-BYTE 8) bytes for CODE.
When UTF8-P is nil or CODE < 128, emits one byte (low 8 bits)."
  (declare (type fixnum code))
  (cond
    ((or (not utf8-p) (< code 128))
     (list (logand code #xff)))
    ((< code #x800)
     (list (logior #xc0 (ash code -6))
           (logior #x80 (logand code #x3f))))
    ((< code #x10000)
     (list (logior #xe0 (ash code -12))
           (logior #x80 (logand (ash code -6) #x3f))
           (logior #x80 (logand code #x3f))))
    ((<= code #x10ffff)
     (list (logior #xf0 (ash code -18))
           (logior #x80 (logand (ash code -12) #x3f))
           (logior #x80 (logand (ash code -6) #x3f))
           (logior #x80 (logand code #x3f))))
    (t
     (list (logand code #xff)))))

(defun codes-to-utf8-vector (codes &optional (utf8-p t))
  "Encode a list of character codes CODES into a UB8-VECTOR."
  ;; Accumulates variable-length byte sequences.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((bytes nil))
    (dolist (code codes)
      (dolist (b (code-to-utf8-bytes code utf8-p))
        (push b bytes)))
    (let* ((list (nreverse bytes))
           (vec (make-array (length list) :element-type '(unsigned-byte 8))))
      (loop for b in list
            for i of-type fixnum from 0
            do (setf (aref vec i) b))
      vec)))

(declaim (inline utf8-cont-p utf8-decode-sap))
(defun utf8-cont-p (byte)
  (declare (type (unsigned-byte 8) byte))
  (= (logand byte #xc0) #x80))

(defun utf8-decode-sap (sap pos stop)
  "Decode one UTF-8 character starting at POS (< STOP) in SAP.
Returns (VALUES CODEPOINT NEXT-POS). Invalid or truncated sequences fall
back to a single raw byte."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum pos stop)
           (optimize (speed 3) (safety 0)))
  (let ((b0 (sb-sys:sap-ref-8 sap pos)))
    (declare (type (unsigned-byte 8) b0))
    (when (< b0 128)
      (return-from utf8-decode-sap (values b0 (1+ pos))))
    (cond
      ((and (= (logand b0 #xe0) #xc0)
            (<= (+ pos 2) stop))
       (let ((b1 (sb-sys:sap-ref-8 sap (1+ pos))))
         (if (utf8-cont-p b1)
             (let ((cp (logior (ash (logand b0 #x1f) 6)
                               (logand b1 #x3f))))
               (if (>= cp #x80)
                   (values cp (+ pos 2))
                   (values b0 (1+ pos))))
             (values b0 (1+ pos)))))
      ((and (= (logand b0 #xf0) #xe0)
            (<= (+ pos 3) stop))
       (let ((b1 (sb-sys:sap-ref-8 sap (1+ pos)))
             (b2 (sb-sys:sap-ref-8 sap (+ pos 2))))
         (if (and (utf8-cont-p b1) (utf8-cont-p b2))
             (let ((cp (logior (ash (logand b0 #x0f) 12)
                               (ash (logand b1 #x3f) 6)
                               (logand b2 #x3f))))
               (if (and (>= cp #x800) (not (<= #xd800 cp #xdfff)))
                   (values cp (+ pos 3))
                   (values b0 (1+ pos))))
             (values b0 (1+ pos)))))
      ((and (= (logand b0 #xf8) #xf0)
            (<= (+ pos 4) stop))
       (let ((b1 (sb-sys:sap-ref-8 sap (1+ pos)))
             (b2 (sb-sys:sap-ref-8 sap (+ pos 2)))
             (b3 (sb-sys:sap-ref-8 sap (+ pos 3))))
         (if (and (utf8-cont-p b1) (utf8-cont-p b2) (utf8-cont-p b3))
             (let ((cp (logior (ash (logand b0 #x07) 18)
                               (ash (logand b1 #x3f) 12)
                               (ash (logand b2 #x3f) 6)
                               (logand b3 #x3f))))
               (if (<= #x10000 cp #x10ffff)
                   (values cp (+ pos 4))
                   (values b0 (1+ pos))))
             (values b0 (1+ pos)))))
      (t
       (values b0 (1+ pos))))))

;;; common.cl ends here

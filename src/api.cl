;;; api.cl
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

;;; Shared execution helpers (mmap / fd streaming) and programmatic / REPL API
;;; for sed (`compile-script', `sed-string', `sed').

;;; Code:

(in-package :sed.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +fadv-willneed+ 3)

;;; Shared fd / mmap execution helpers

(defun read-all-fd (fd)
  "Read all bytes from non-seekable FD into a UB8-VECTOR.
Returns (VALUES VECTOR NIL) or (VALUES NIL ERRNO)."
  (declare (type fixnum fd))
  ;; Dynamic chunk list concatenation.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buf (make-array 65536 :element-type '(unsigned-byte 8)))
        (chunks nil)
        (total 0))
    (declare (type fixnum total))
    (sb-sys:with-pinned-objects (buf)
      (loop
        with sap = (sb-sys:vector-sap buf)
        for n of-type fixnum = (%read fd sap 65536) do
          (cond ((> n 0)
                 (push (subseq buf 0 n) chunks)
                 (incf total n))
                ((= n 0) (return))
                ((/= (errno) sb-posix:eintr)
                 (return-from read-all-fd (values nil (errno)))))))
    (let ((all (make-array total :element-type '(unsigned-byte 8)))
          (pos total))
      (declare (type fixnum pos))
      (dolist (chunk chunks (values all nil))
        (decf pos (length (the ub8-vector chunk)))
        (replace all (the ub8-vector chunk) :start1 pos)))))

(defstruct (fast-stream (:conc-name fstream-) (:copier nil))
  "The state of %PROCESS-FD-STREAMING-FAST: a buffer of the bytes read, how
many of them are valid, and the slab that holds what is written."
  (buf nil :type ub8-vector)
  (valid 0 :type fixnum)
  (slab nil :type out-slab))

(declaim (inline %fstream-read))
(defun %fstream-read (fs in-fd read-size)
  "Read up to READ-SIZE bytes from IN-FD into the buffer of FS, after the valid
ones, which makes room for them.  Return what %READ returns."
  (declare (type fast-stream fs)
           (type fixnum in-fd read-size)
           ;; a SAP is boxed to read into the buffer
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((need (+ (fstream-valid fs) read-size))
        (buf (fstream-buf fs)))
    (when (> need (length buf))
      (let ((new (make-array (max need (* 2 (length buf)))
                             :element-type '(unsigned-byte 8))))
        (when (plusp (fstream-valid fs))
          (replace new buf :end2 (fstream-valid fs)))
        (setf (fstream-buf fs) new
              buf new)))
    (sb-sys:with-pinned-objects (buf)
      (%read in-fd (sb-sys:sap+ (sb-sys:vector-sap buf) (fstream-valid fs))
             read-size))))

(declaim (inline %fstream-last-delim))
(defun %fstream-last-delim (fs delim)
  "The position of the last DELIM byte among the valid ones of FS, or -1."
  (declare (type fast-stream fs)
           ;; a SAP is boxed to search the buffer
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buf (fstream-buf fs)))
    (sb-sys:with-pinned-objects (buf)
      (simd-find-u8-sap-backward (sb-sys:vector-sap buf) 0 (fstream-valid fs)
                                 delim))))

(declaim (inline %fstream-flush))
(defun %fstream-flush (fs out-fd)
  "Write what the slab of FS holds to OUT-FD, and empty it.  Return nil, or the
errno of a failed write."
  (declare (type fast-stream fs)
           (type fixnum out-fd)
           ;; a SAP is boxed to write the slab
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((slab (fstream-slab fs))
         (slen (slab-len slab)))
    (when (plusp slen)
      (let ((werr (sb-sys:with-pinned-objects ((slab-buf slab))
                    (full-write out-fd (sb-sys:vector-sap (slab-buf slab))
                                slen))))
        (setf (slab-len slab) 0)
        werr))))

(declaim (inline %fstream-process))
(defun %fstream-process (fs spec regs end out-fd)
  "Run the substitution SPEC on the first END bytes of the buffer of FS, and
write the result to OUT-FD.  REGS are the registers to match with.  Return nil,
or the errno of a failed write."
  (declare (type fast-stream fs)
           (type fixnum end out-fd)
           ;; a SAP is boxed to run the substitution on the buffer
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buf (fstream-buf fs)))
    (sb-sys:with-pinned-objects (buf)
      (sed-subst-chunk spec (sb-sys:vector-sap buf) 0 end (fstream-slab fs)
                       regs)))
  (%fstream-flush fs out-fd))

(declaim (inline %fstream-drop))
(defun %fstream-drop (fs prefix)
  "Remove the first PREFIX bytes from the valid ones of FS."
  (declare (type fast-stream fs)
           (type fixnum prefix))
  (let ((rem (- (fstream-valid fs) prefix))
        (buf (fstream-buf fs)))
    (when (plusp rem)
      (replace buf buf :start2 prefix :end2 (fstream-valid fs)))
    (setf (fstream-valid fs) rem)))

(defun %process-fd-streaming-fast (spec in-fd out-fd &key unbuffered)
  "Stream IN-FD through the fast substitution SPEC in bounded chunks, without
buffering all of it, and write the result to OUT-FD.  A true UNBUFFERED reads
in small pieces.  Return the exit status, and after a failure the kind of it,
:READ or :WRITE, and the errno."
  (declare (type subst-spec spec)
           (type fixnum in-fd out-fd)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with read-size of-type fixnum = (if unbuffered 4096 (* 256 1024))
        with delim = (sspec-line-delim spec)
        with fs = (make-fast-stream
                   :buf (make-array (* 2 read-size)
                                    :element-type '(unsigned-byte 8))
                   :slab (make-out-slab
                          :buf (make-array (* 2 read-size)
                                           :element-type '(unsigned-byte 8))))
        with regs = (if (sspec-regex-p spec)
                        (make-regexp-registers (sspec-regexp spec))
                        (make-array 2 :element-type 'fixnum
                                      :initial-element -1))
        for n of-type fixnum = (%fstream-read fs in-fd read-size)
        do (cond
             ((> n 0)
              (incf (fstream-valid fs) n)
              (let ((prefix (1+ (%fstream-last-delim fs delim))))
                (when (plusp prefix)
                  (let ((werr (%fstream-process fs spec regs prefix out-fd)))
                    (when werr
                      (return (values +exit-fatal+ :write werr))))
                  (%fstream-drop fs prefix))))
             ((= n 0)
              (when (plusp (fstream-valid fs))
                (let ((werr (%fstream-process fs spec regs (fstream-valid fs)
                                              out-fd)))
                  (when werr
                    (return (values +exit-fatal+ :write werr)))))
              (return (values 0 nil nil)))
             ((/= (errno) sb-posix:eintr)
              (return (values +exit-fatal+ :read (errno)))))))

(declaim (inline %kernel-status))
(defun %kernel-status (werr)
  "The values of DISPATCH-PROGRAM for a kernel that ended with the write error
WERR, which is nil if it wrote it all."
  (values (if werr +exit-fatal+ 0) werr nil))

(declaim (inline %dispatch-parallel))
(defun %dispatch-parallel (fkind program sap len out-fd threads release-mmap-p)
  "Run the kernel FKIND, :SUBST, :FILTER or :TRANSLIT, of PROGRAM on
SAP[0..LEN).  The other arguments are those of DISPATCH-PROGRAM."
  (declare (type sed-program program)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads)
           ;; the SAP is boxed to call the kernels
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fdata (sed-program-fast-data program)))
    (%kernel-status
     (ecase fkind
       (:subst
        (sed-subst-sap-parallel (the subst-spec fdata) sap len out-fd
                                :threads threads
                                :release-mmap-p release-mmap-p))
       (:filter
        (sed-filter-sap-parallel (getf fdata :regexp)
                                 (getf fdata :keep-matching-p)
                                 sap len out-fd
                                 :threads threads
                                 :release-mmap-p release-mmap-p))
       (:translit
        (sed-translit-sap-parallel sap len (sed-program-line-delim program)
                                   (yspec-lut fdata)
                                   (yspec-contiguous-p fdata)
                                   (yspec-range-lo fdata)
                                   (yspec-range-hi fdata)
                                   (yspec-range-delta fdata)
                                   out-fd
                                   :threads threads
                                   :release-mmap-p release-mmap-p))))))

(declaim (inline %dispatch-lines))
(defun %dispatch-lines (fkind program sap len out-fd threads release-mmap-p
                        in-fd last-file-p)
  "Run the kernel FKIND, one of those that pick lines by their number, of
PROGRAM on SAP[0..LEN).  The other arguments are those of DISPATCH-PROGRAM."
  (declare (type sed-program program)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads)
           ;; the SAP is boxed to call the kernels
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fdata (sed-program-fast-data program))
        (delim (sed-program-line-delim program)))
    (%kernel-status
     (ecase fkind
       (:head
        (sed-head-sap sap len delim (car fdata) (cdr fdata) out-fd
                      :threads threads
                      :release-mmap-p release-mmap-p
                      :in-fd in-fd))
       (:tail
        (sed-tail-sap sap len delim out-fd))
       (:head-tail
        (or (sed-head-sap sap len delim 1 1 out-fd
                          :threads threads
                          :release-mmap-p release-mmap-p)
            (sed-tail-sap sap len delim out-fd)))
       (:trim-lines
        (destructuring-bind (skip-head . drop-tail-p) fdata
          (sed-trim-lines-sap sap len delim skip-head drop-tail-p out-fd
                              :threads threads
                              :release-mmap-p release-mmap-p
                              :in-fd in-fd)))
       (:not-last-subst
        (sed-not-last-subst-sap fdata sap len out-fd
                                :threads threads
                                :last-file-p last-file-p
                                :release-mmap-p release-mmap-p))))))

(declaim (inline %dispatch-quit))
(defun %dispatch-quit (fkind program sap len out-fd threads release-mmap-p
                       in-fd)
  "Run the kernel FKIND, :QUIT-LINE or :QUIT-REGEX, of PROGRAM on SAP[0..LEN).
The other arguments are those of DISPATCH-PROGRAM."
  (declare (type sed-program program)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads)
           ;; the SAP is boxed to call the kernels
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fdata (sed-program-fast-data program))
        (delim (sed-program-line-delim program)))
    (ecase fkind
      (:quit-line
       (destructuring-bind (limit before-p exit-code) fdata
         (let* ((werr (unless (or (sed-program-quiet-p program) (<= limit 0))
                        (sed-head-sap sap len delim 1 limit out-fd
                                      :threads threads
                                      :release-mmap-p release-mmap-p
                                      :in-fd in-fd)))
                (hit-p (cond (werr nil)
                             ((zerop exit-code) t)
                             (t
                              (let ((ln (if before-p (1+ limit) limit)))
                                (< (sed-resolve-line-bounds-sap
                                    sap len delim ln ln
                                    :threads threads
                                    :release-mmap-p release-mmap-p)
                                   len))))))
           (values (if werr +exit-fatal+ (if hit-p exit-code 0))
                   werr hit-p))))
      (:quit-regex
       (destructuring-bind (re before-p exit-code) fdata
         (multiple-value-bind (werr matched-p)
             (sed-quit-regex-sap re sap len out-fd
                                 :threads threads
                                 :quiet-p (sed-program-quiet-p program)
                                 :quit-before-p before-p
                                 :release-mmap-p release-mmap-p)
           (values (if werr +exit-fatal+ (if matched-p exit-code 0))
                   werr matched-p)))))))

(declaim (inline %dispatch-step))
(defun %dispatch-step (fkind program sap len out-fd threads release-mmap-p
                       filename)
  "Run the kernel FKIND, :STEP-PRINT or :STEP-FILENAME, of PROGRAM on
SAP[0..LEN).  The other arguments are those of DISPATCH-PROGRAM."
  (declare (type sed-program program)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads)
           ;; the SAP is boxed to call the kernels
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (destructuring-bind (start . step) (sed-program-fast-data program)
    (%kernel-status
     (ecase fkind
       (:step-print
        (sed-step-sap sap len (sed-program-line-delim program) start step
                      out-fd
                      :threads threads
                      :release-mmap-p release-mmap-p))
       (:step-filename
        (sed-step-sap sap len (sed-program-line-delim program) start step
                      out-fd
                      :threads threads
                      :filename-bytes (string-bytes filename)
                      :quiet-p (sed-program-quiet-p program)
                      :release-mmap-p release-mmap-p))))))

(declaim (inline %dispatch-range))
(defun %dispatch-range (fkind program sap len out-fd threads release-mmap-p)
  "Run the kernel FKIND, one of those for a range of lines or a regexp, of
PROGRAM on SAP[0..LEN).  The other arguments are those of DISPATCH-PROGRAM."
  (declare (type sed-program program)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads)
           ;; the SAP is boxed to call the kernels
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fdata (sed-program-fast-data program)))
    (%kernel-status
     (ecase fkind
       (:range-subst
        (sed-range-subst-sap (getf fdata :spec) sap len
                             (getf fdata :start-line)
                             (getf fdata :end-line)
                             out-fd
                             :threads threads
                             :release-mmap-p release-mmap-p))
       (:filter-write
        (destructuring-bind (re neg wpath) fdata
          (sed-filter-write-sap re neg (sed-program-quiet-p program)
                                wpath sap len out-fd
                                :threads threads
                                :release-mmap-p release-mmap-p)))
       (:subst-write
        (sed-subst-write-sap (the subst-spec fdata) sap len out-fd
                             :threads threads
                             :release-mmap-p release-mmap-p))
       (:regex-range-subst
        (destructuring-bind (re1 re2 neg spec) fdata
          (sed-regex-range-subst-sap re1 re2 neg spec sap len out-fd
                                     :threads threads
                                     :release-mmap-p release-mmap-p)))
       (:regex-range-filter
        (destructuring-bind (re1 re2 keep-active) fdata
          (sed-regex-range-filter-sap re1 re2 keep-active sap len out-fd
                                      :threads threads
                                      :release-mmap-p release-mmap-p)))))))

(defun dispatch-program (program sap len out-fd
                        &key (threads (min 8 (ncpus)))
                             state (last-file-p t)
                             release-mmap-p
                             in-fd
                             (filename "-"))
  "Run SED-PROGRAM over SAP[0..LEN) writing output to OUT-FD. Uses a fast
kernel if the script has one, else INTERPRET-PROGRAM.
Returns (VALUES EXIT-STATUS WRITE-ERRNO QUIT-P)."
  (declare (type sed-program program)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads)
           ;; the SAP is boxed to call the kernels
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fkind (sed-program-fast-kind program))
        (single-stream-p (and (null state) last-file-p)))
    (flet ((general ()
             (%execute-general-vm program sap len out-fd state last-file-p
                                  release-mmap-p filename)))
      (declare (inline general))
      (case fkind
        ((:subst :filter :translit)
         (%dispatch-parallel fkind program sap len out-fd threads
                             release-mmap-p))
        ((:head :tail :head-tail :trim-lines :not-last-subst)
         (if single-stream-p
             (%dispatch-lines fkind program sap len out-fd threads
                              release-mmap-p in-fd last-file-p)
             (general)))
        ((:quit-line :quit-regex)
         (if single-stream-p
             (%dispatch-quit fkind program sap len out-fd threads
                             release-mmap-p in-fd)
             (general)))
        ((:step-print :step-filename)
         (if single-stream-p
             (%dispatch-step fkind program sap len out-fd threads
                             release-mmap-p filename)
             (general)))
        ((:range-subst :filter-write :subst-write :regex-range-subst
          :regex-range-filter)
         (if single-stream-p
             (%dispatch-range fkind program sap len out-fd threads
                              release-mmap-p)
             (general)))
        (t
         (general))))))

(defun %execute-general-vm (program sap len out-fd state last-file-p
                            &optional release-mmap-p (filename "-"))
  (declare (type sed-program program)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((slab (make-out-slab :buf (make-array (max 4096 (min (* 2 1024 1024) len))
                                              :element-type '(unsigned-byte 8)))))
    (multiple-value-bind (rc next-line quit-p werr0)
        (interpret-program program sap len slab
                           :state state :last-file-p last-file-p
                           :out-fd out-fd :release-mmap-p release-mmap-p
                           :filename filename)
      (declare (ignore next-line))
      (let ((werr (or werr0
                      (when (plusp (slab-len slab))
                        (sb-sys:with-pinned-objects ((slab-buf slab))
                          (full-write out-fd (sb-sys:vector-sap (slab-buf slab))
                                      (slab-len slab)))))))
        (values (if werr +exit-fatal+ rc) werr quit-p)))))

(defun %pread-all (fd offset buf max-bytes)
  "Read up to MAX-BYTES starting at OFFSET from FD into UB8-VECTOR BUF.
Returns (VALUES BYTES-READ ERRNO)."
  (declare (type fixnum fd offset max-bytes)
           (type ub8-vector buf)
           (optimize (speed 3) (safety 0)))
  (let ((done 0))
    (declare (type fixnum done))
    (sb-sys:with-pinned-objects (buf)
      (loop
        with sap = (sb-sys:vector-sap buf)
        while (< done max-bytes)
        do (let ((n (%pread fd (sb-sys:sap+ sap done)
                            (- max-bytes done)
                            (+ offset done))))
             (declare (type fixnum n))
             (cond ((> n 0) (incf done n))
                   ((= n 0) (return))
                   ((/= (errno) sb-posix:eintr)
                    (return-from %pread-all (values done (errno))))))))
    (values done nil)))

(defun %write-tail-pread (fd size delim out-fd)
  "Write only the final DELIM-delimited record of FD (size SIZE) without mmap
when it fits in the trailing 64 KiB window. Returns (VALUES HANDLED-P WRITE-ERRNO)."
  (declare (type fixnum fd size out-fd)
           (type (unsigned-byte 8) delim)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((win (min size 65536))
         (off (- size win))
         (buf (make-array win :element-type '(unsigned-byte 8))))
    (declare (type fixnum win off))
    (multiple-value-bind (got rerr) (%pread-all fd off buf win)
      (when (or rerr (/= got win) (<= got 0))
        (return-from %write-tail-pread (values nil nil)))
      (let ((search-end (if (= (aref buf (1- got)) delim) (1- got) got)))
        (declare (type fixnum search-end))
        (sb-sys:with-pinned-objects (buf)
          (let* ((sap (sb-sys:vector-sap buf))
                 (prev (if (<= search-end 0)
                           -1
                           (simd-find-u8-sap-backward sap 0 search-end delim))))
            (declare (type fixnum prev))
            (if (or (>= prev 0) (zerop off))
                (let ((start (if (< prev 0) 0 (1+ prev))))
                  (declare (type fixnum start))
                  (values t (if (> got start)
                                (full-write
                                 out-fd (sb-sys:sap+ sap start) (- got start))
                                nil)))
                (values nil nil))))))))

(defun %write-head-tail-pread (fd size delim out-fd)
  "Execute -n '1p;$p' via bounded pread without mmap when line 1 and the last
line each fit inside 64 KiB. Returns (VALUES HANDLED-P WRITE-ERRNO)."
  (declare (type fixnum fd size out-fd)
           (type (unsigned-byte 8) delim)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((win (min size 65536))
         (buf (make-array win :element-type '(unsigned-byte 8))))
    (declare (type fixnum win))
    (multiple-value-bind (got rerr) (%pread-all fd 0 buf win)
      (when (or rerr (/= got win) (<= got 0))
        (return-from %write-head-tail-pread (values nil nil)))
      (sb-sys:with-pinned-objects (buf)
        (let* ((sap (sb-sys:vector-sap buf))
               (nl (simd-find-u8-sap-forward sap 0 got delim)))
          (declare (type fixnum nl))
          (when (and (< nl 0) (< got size))
            (return-from %write-head-tail-pread (values nil nil)))
          (let* ((head-end (if (< nl 0) got (1+ nl)))
                 (werr (full-write out-fd sap head-end)))
            (when werr
              (return-from %write-head-tail-pread (values t werr))))
          (if (<= size win)
              (let ((search-end (if (= (aref buf (1- got)) delim) (1- got) got)))
                (declare (type fixnum search-end))
                (let* ((prev (if (<= search-end 0)
                                 -1
                                 (simd-find-u8-sap-backward sap 0 search-end delim)))
                       (tail-start (if (< prev 0) 0 (1+ prev))))
                  (declare (type fixnum prev tail-start))
                  (values t (if (> got tail-start)
                                (full-write out-fd (sb-sys:sap+ sap tail-start)
                                            (- got tail-start))
                                nil))))
              (%write-tail-pread fd size delim out-fd)))))))

(defun %trim-lines-cfr (in-fd size delim skip-head drop-tail-p out-fd)
  "Trim leading/trailing lines via bounded pread + copy_file_range(2) without mmap.
Returns (VALUES HANDLED-P WRITE-ERRNO)."
  (declare (type fixnum in-fd size skip-head out-fd)
           (type (unsigned-byte 8) delim)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  #-linux
  (declare (ignore in-fd size delim skip-head drop-tail-p out-fd))
  #-linux
  (values nil nil)
  #+linux
  (let ((start 0)
        (end size))
    (declare (type fixnum start end))
    (when (plusp skip-head)
      (when (> skip-head 4096)
        (return-from %trim-lines-cfr (values nil nil)))
      (let* ((win (min size 65536))
             (buf (make-array win :element-type '(unsigned-byte 8))))
        (declare (type fixnum win))
        (multiple-value-bind (got rerr) (%pread-all in-fd 0 buf win)
          (when (or rerr (/= got win) (<= got 0))
            (return-from %trim-lines-cfr (values nil nil)))
          (sb-sys:with-pinned-objects (buf)
            (multiple-value-bind (off rem)
                (simd-find-nth-u8-sap-forward (sb-sys:vector-sap buf) 0 got delim skip-head)
              (declare (type fixnum off rem))
              (when (and (plusp rem) (< got size))
                (return-from %trim-lines-cfr (values nil nil)))
              (setf start off))))))
    (when drop-tail-p
      (let* ((win (min size 65536))
             (off (- size win))
             (buf (make-array win :element-type '(unsigned-byte 8))))
        (declare (type fixnum win off))
        (multiple-value-bind (got rerr) (%pread-all in-fd off buf win)
          (when (or rerr (/= got win) (<= got 0))
            (return-from %trim-lines-cfr (values nil nil)))
          (let ((search-end (if (= (aref buf (1- got)) delim) (1- got) got)))
            (declare (type fixnum search-end))
            (sb-sys:with-pinned-objects (buf)
              (let ((prev (if (<= search-end 0)
                              -1
                              (simd-find-u8-sap-backward
                               (sb-sys:vector-sap buf) 0 search-end delim))))
                (declare (type fixnum prev))
                (unless (or (>= prev 0) (zerop off))
                  (return-from %trim-lines-cfr (values nil nil)))
                (setf end (+ off (if (< prev 0) 0 (1+ prev))))))))))
    (if (<= end start)
        (values t nil)
        (%copy-fd-range in-fd start out-fd (- end start)))))

(defun %process-head-or-quit-fd (in-fd out-fd delim n1 n2 quiet-p)
  "Stream lines N1..N2 from IN-FD via bounded read(2) without full-file mmap.
Returns (VALUES EXIT-STATUS KIND ERRNO)."
  (declare (type fixnum in-fd out-fd n1 n2)
           (type (unsigned-byte 8) delim)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((skip-rem (max 0 (1- n1)))
         (take-rem (max 0 (- n2 skip-rem)))
         (total-need (+ skip-rem take-rem))
         (buf-sz (if (<= total-need 256) 65536 (* 512 1024)))
         (buf (make-array buf-sz :element-type '(unsigned-byte 8))))
    (declare (type fixnum skip-rem take-rem total-need buf-sz))
    (when (zerop take-rem)
      (return-from %process-head-or-quit-fd (values 0 nil nil)))
    (sb-sys:with-pinned-objects (buf)
      (loop with sap = (sb-sys:vector-sap buf)
            for n of-type fixnum = (%read in-fd sap buf-sz) do
        (cond
          ((> n 0)
           (let ((cur 0))
             (declare (type fixnum cur))
             (when (plusp skip-rem)
               (multiple-value-bind (off rem)
                   (simd-find-nth-u8-sap-forward sap 0 n delim skip-rem)
                 (declare (type fixnum off rem))
                 (setf cur off
                       skip-rem rem)))
             (when (and (zerop skip-rem) (< cur n) (plusp take-rem))
               (multiple-value-bind (off rem)
                   (simd-find-nth-u8-sap-forward sap cur n delim take-rem)
                 (declare (type fixnum off rem))
                 (unless quiet-p
                   (let ((werr (full-write out-fd (sb-sys:sap+ sap cur) (- off cur))))
                     (when werr
                       (return-from %process-head-or-quit-fd
                         (values +exit-fatal+ :write werr)))))
                 (setf take-rem rem)
                 (when (zerop take-rem)
                   (return-from %process-head-or-quit-fd (values 0 nil nil)))))))
          ((= n 0)
           (return-from %process-head-or-quit-fd (values 0 nil nil)))
          ((/= (errno) sb-posix:eintr)
           (return-from %process-head-or-quit-fd
             (values +exit-fatal+ :read (errno)))))))))

(defun %pread-sap-all (fd sap count offset)
  "Read up to COUNT bytes from FD at OFFSET into SAP, retrying on EINTR.
Returns (VALUES BYTES-READ ERRNO-OR-NIL)."
  (declare (type fixnum fd count offset)
           (type sb-sys:system-area-pointer sap)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((done 0))
    (declare (type fixnum done))
    (loop while (< done count)
          do (let ((n (%pread fd (sb-sys:sap+ sap done) (- count done) (+ offset done))))
               (declare (type fixnum n))
               (cond
                 ((> n 0) (incf done n))
                 ((= n 0) (return-from %pread-sap-all (values done nil)))
                 ((/= (errno) sb-posix:eintr)
                  (return-from %pread-sap-all (values done (errno)))))))
    (values done nil)))

(defun %locate-delim-in-wave (buf-sap wchunks sub-starts sub-ends sub-counts delim start-pos rem)
  "Find byte offset right after the REM-th DELIM starting at START-POS in a wave.
Uses worker-computed SUB-COUNTS to skip full sub-chunks in O(1).
Returns (VALUES NEXT-POS REMAINING)."
  (declare (type sb-sys:system-area-pointer buf-sap)
           (type fixnum wchunks start-pos rem)
           (type fixnum-vector sub-starts sub-ends sub-counts)
           (type (unsigned-byte 8) delim)
           (optimize (speed 3) (safety 0)))
  (loop with wlen of-type fixnum = (aref sub-ends (1- wchunks))
        for j of-type fixnum from 0 below wchunks
        for cs of-type fixnum = (aref sub-starts j)
        for ce of-type fixnum = (aref sub-ends j)
        when (> ce start-pos) do
          (if (<= start-pos cs)
              (let ((c (aref sub-counts j)))
                (declare (type fixnum c))
                (if (> rem c)
                    (decf rem c)
                    (multiple-value-bind (pos r2)
                        (simd-find-nth-u8-sap-forward buf-sap cs ce delim rem)
                      (declare (type fixnum pos r2))
                      (return-from %locate-delim-in-wave (values pos r2)))))
              (multiple-value-bind (pos r2)
                  (simd-find-nth-u8-sap-forward buf-sap start-pos ce delim rem)
                (declare (type fixnum pos r2))
                (when (zerop r2)
                  (return-from %locate-delim-in-wave (values pos 0)))
                (setf rem r2)))
        finally (return (values wlen rem))))

(defun %dispatch-pread-count-wave (lease in-fd buf-sap off wlen delim k
                                   sub-starts sub-ends sub-counts sub-errs)
  "Partition [0..WLEN) across up to K workers to pread(2) into BUF-SAP and count DELIM.
Returns the number of sub-chunks dispatched."
  (declare (type fixnum in-fd off wlen k)
           (type sb-sys:system-area-pointer buf-sap)
           (type (unsigned-byte 8) delim)
           (type fixnum-vector sub-starts sub-ends sub-counts sub-errs)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((wchunks (min k (max 1 (the fixnum (ash (+ wlen 131071) -17)))))
         (raw-step (truncate wlen wchunks))
         (step-bytes (max 4096 (logand (+ raw-step 4095) (lognot 4095)))))
    (declare (type fixnum wchunks raw-step step-bytes))
    (dotimes (j-idx wchunks)
      (let* ((j j-idx)
             (cs (the fixnum (if (= j 0) 0 (aref sub-ends (1- j)))))
             (ce (if (= j (1- wchunks))
                     wlen
                     (min wlen (the fixnum (+ cs step-bytes))))))
        (declare (type fixnum cs ce))
        (setf (aref sub-starts j) cs
              (aref sub-ends j) ce
              (aref sub-counts j) 0
              (aref sub-errs j) 0)
        (dispatch-worker
         lease j
         (lambda (worker-buf)
           (declare (ignore worker-buf))
           (multiple-value-bind (got rerr)
               (%pread-sap-all in-fd (sb-sys:sap+ buf-sap cs) (- ce cs) (+ off cs))
             (declare (type fixnum got))
             (setf (aref sub-errs j) (or rerr 0))
             (when (and (null rerr) (> got 0))
               (setf (aref sub-counts j)
                     (simd-count-u8-sap buf-sap cs (the fixnum (+ cs got)) delim))))))))
    wchunks))

(defun %finish-pread-count-wave (lease wchunks sub-errs)
  "Wait for all WCHUNKS workers in LEASE and return any read errno, or NIL."
  (declare (type fixnum wchunks)
           (type fixnum-vector sub-errs)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((err (wait-lease lease)))
    (when err (error err)))
  (dotimes (j wchunks nil)
    (let ((se (aref sub-errs j)))
      (when (/= se 0)
        (return se)))))

(declaim (inline %head-wave-bounds))
(defun %head-wave-bounds (cur-sap wchunks sub-starts sub-ends sub-counts delim
                          cur-wlen skip-rem take-rem)
  "Compute [START-POS..END-POS) to emit in the current wave and updated remaining counts.
Returns (VALUES START-POS END-POS NEW-SKIP-REM NEW-TAKE-REM)."
  (declare (type sb-sys:system-area-pointer cur-sap)
           (type fixnum wchunks cur-wlen skip-rem take-rem)
           (type fixnum-vector sub-starts sub-ends sub-counts)
           (type (unsigned-byte 8) delim)
           (optimize (speed 3) (safety 0)))
  (let ((start-pos 0)
        (end-pos cur-wlen))
    (declare (type fixnum start-pos end-pos))
    (when (plusp skip-rem)
      (multiple-value-bind (pos rem)
          (%locate-delim-in-wave cur-sap wchunks sub-starts sub-ends
                                 sub-counts delim 0 skip-rem)
        (declare (type fixnum pos rem))
        (setf start-pos pos
              skip-rem rem)))
    (when (and (zerop skip-rem) (< start-pos cur-wlen))
      (multiple-value-bind (pos rem)
          (%locate-delim-in-wave cur-sap wchunks sub-starts sub-ends
                                 sub-counts delim start-pos take-rem)
        (declare (type fixnum pos rem))
        (setf end-pos pos
              take-rem rem)))
    (values start-pos end-pos skip-rem take-rem)))

(defstruct (wave-pipe (:conc-name wp-) (:copier nil))
  "The state of an executor that reads a file in waves with the workers of a
lease, into two buffers in turn, and handles one wave while the next is read."
  (lease nil)
  (k 0 :type fixnum)
  (in-fd 0 :type fixnum)
  (size 0 :type fixnum)
  (delim 0 :type (unsigned-byte 8))
  (wave-bytes 0 :type fixnum)
  (buf0 (make-array 0 :element-type '(unsigned-byte 8)) :type ub8-vector)
  (buf1 (make-array 0 :element-type '(unsigned-byte 8)) :type ub8-vector)
  (sub-errs (make-array 0 :element-type 'fixnum) :type fixnum-vector)
  ;; where the wave that is handled begins in the file, how long it is, how
  ;; many sub-chunks it has, and which buffer holds it
  (off 0 :type fixnum)
  (cur-wlen 0 :type fixnum)
  (wchunks 0 :type fixnum)
  (cur-idx 0 :type fixnum)
  ;; true while a wave is being read
  (in-flight nil))

(declaim (inline %wave-buffer %wave-array))
(defun %wave-buffer (n)
  "A new buffer of N bytes."
  (declare (type (and fixnum unsigned-byte) n))
  (make-array n :element-type '(unsigned-byte 8)))

(defun %wave-array (k)
  "A new array of K zeros, for what the K workers of a lease find."
  (declare (type (and fixnum unsigned-byte) k))
  (make-array k :element-type 'fixnum :initial-element 0))

(defmacro %with-wave-buffers ((pipe) &body body)
  "Run BODY with the buffers of PIPE pinned, so that their SAPs stay valid."
  `(sb-sys:with-pinned-objects ((wp-buf0 ,pipe) (wp-buf1 ,pipe))
     ,@body))

(declaim (inline %wp-sap))
(defun %wp-sap (pipe idx)
  "The SAP of the buffer number IDX, 0 or 1, of PIPE, which is valid where the
buffers are pinned."
  (declare (type wave-pipe pipe)
           (type fixnum idx)
           ;; the SAP is boxed when the function is compiled by itself
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-sys:vector-sap (if (zerop idx) (wp-buf0 pipe) (wp-buf1 pipe))))

(declaim (inline %wp-start))
(defun %wp-start (pipe idx off len starts ends counts)
  "Start reading LEN bytes from OFF in the file of PIPE into its buffer IDX.
STARTS, ENDS and COUNTS get what the workers find.  Return the number of
sub-chunks."
  (declare (type wave-pipe pipe)
           (type fixnum idx off len)
           (type fixnum-vector starts ends counts)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (setf (wp-in-flight pipe) t)
  (%dispatch-pread-count-wave (wp-lease pipe) (wp-in-fd pipe)
                              (%wp-sap pipe idx) off len (wp-delim pipe)
                              (wp-k pipe) starts ends counts
                              (wp-sub-errs pipe)))

(declaim (inline %wp-wait))
(defun %wp-wait (pipe)
  "Wait for the wave that is being read.  Return a read errno, or nil."
  (declare (type wave-pipe pipe))
  (let ((rerr (%finish-pread-count-wave (wp-lease pipe) (wp-wchunks pipe)
                                        (wp-sub-errs pipe))))
    (setf (wp-in-flight pipe) nil)
    rerr))

(defstruct (head-pipe (:include wave-pipe) (:conc-name hp-) (:copier nil))
  "A wave pipe that writes the lines from the SKIP-REM+1th on, TAKE-REM of
them."
  (starts (make-array 0 :element-type 'fixnum) :type fixnum-vector)
  (ends (make-array 0 :element-type 'fixnum) :type fixnum-vector)
  (counts (make-array 0 :element-type 'fixnum) :type fixnum-vector)
  (skip-rem 0 :type fixnum)
  (take-rem 0 :type fixnum))

(defun %head-pipe-step (pipe out-fd)
  "Handle the wave of PIPE that has been read: write the lines that are wanted,
and start reading the next wave.  Return nil to go on, or the values that end
the executor: the exit status, and after an error its kind and errno."
  (declare (type head-pipe pipe)
           (type fixnum out-fd)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((rerr (%wp-wait pipe)))
    (when rerr
      (return-from %head-pipe-step (values +exit-fatal+ :read rerr))))
  (let* ((cur-sap (%wp-sap pipe (wp-cur-idx pipe)))
         (next-off (+ (wp-off pipe) (wp-cur-wlen pipe))))
    (declare (type fixnum next-off))
    (multiple-value-bind (start-pos end-pos nskip ntake)
        (%head-wave-bounds cur-sap (wp-wchunks pipe) (hp-starts pipe)
                           (hp-ends pipe) (hp-counts pipe) (wp-delim pipe)
                           (wp-cur-wlen pipe) (hp-skip-rem pipe)
                           (hp-take-rem pipe))
      (declare (type fixnum start-pos end-pos nskip ntake))
      (setf (hp-skip-rem pipe) nskip
            (hp-take-rem pipe) ntake)
      (let* ((next-wlen (if (and (plusp ntake) (< next-off (wp-size pipe)))
                            (min (wp-wave-bytes pipe)
                                 (- (wp-size pipe) next-off))
                            0))
             (next-idx (- 1 (wp-cur-idx pipe)))
             (next-wchunks (if (plusp next-wlen)
                               (%wp-start pipe next-idx next-off next-wlen
                                          (hp-starts pipe) (hp-ends pipe)
                                          (hp-counts pipe))
                               0)))
        (declare (type fixnum next-wlen next-idx next-wchunks))
        (when (and (zerop nskip) (> end-pos start-pos))
          (let ((werr (full-write out-fd (sb-sys:sap+ cur-sap start-pos)
                                  (- end-pos start-pos))))
            (when werr
              (return-from %head-pipe-step (values +exit-fatal+ :write werr)))))
        (when (zerop next-wlen)
          (return-from %head-pipe-step (values 0 nil nil)))
        (setf (wp-off pipe) next-off
              (wp-cur-wlen pipe) next-wlen
              (wp-wchunks pipe) next-wchunks
              (wp-cur-idx pipe) next-idx)
        nil))))

(defun %head-pipe-run (pipe out-fd)
  "Run PIPE to its end, writing to OUT-FD.  Return the values of
%PROCESS-HEAD-OR-QUIT-PREAD-PARALLEL."
  (declare (type head-pipe pipe)
           (type fixnum out-fd))
  (%with-wave-buffers (pipe)
    (unwind-protect
         (let ((wlen0 (min (wp-wave-bytes pipe) (wp-size pipe))))
           (setf (wp-cur-wlen pipe) wlen0
                 (wp-wchunks pipe) (%wp-start pipe 0 0 wlen0 (hp-starts pipe)
                                              (hp-ends pipe) (hp-counts pipe)))
           (loop (multiple-value-bind (status kind errno)
                     (%head-pipe-step pipe out-fd)
                   (when status
                     (return (values status kind errno))))))
      (when (wp-in-flight pipe)
        (ignore-errors (wait-lease (wp-lease pipe)))))))

(defun %process-head-or-quit-pread-parallel (in-fd out-fd size delim n1 n2
                                             threads)
  "Print the lines N1 to N2, or those before the line LIMIT for LIMITq, of the
file open as IN-FD, SIZE bytes long, with DELIM ending a line.  The file is
read in waves by THREADS workers at most, 512 KiB each, in two buffers in
turn, so that one is written while the other is read.  Return the exit
status, and after an error its kind and errno, or nil three times if no
workers are free."
  (declare (type fixnum in-fd out-fd size n1 n2 threads)
           (type (unsigned-byte 8) delim)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((lease (checkout-workers (min 4 (max 1 threads)))))
    (unwind-protect
         (let ((k (lease-worker-count lease)))
           (declare (type fixnum k))
           (cond
             ((zerop k)
              (values nil nil nil))
             ((<= (1+ (- n2 (max 1 n1))) 0)
              (values 0 nil nil))
             (t
              (%head-pipe-run
               (make-head-pipe :lease lease :k k :in-fd in-fd :size size
                               :delim delim :wave-bytes (* k 512 1024)
                               :buf0 (%wave-buffer (* k 512 1024))
                               :buf1 (%wave-buffer (* k 512 1024))
                               :sub-errs (%wave-array k)
                               :starts (%wave-array k)
                               :ends (%wave-array k)
                               :counts (%wave-array k)
                               :skip-rem (max 0 (1- n1))
                               :take-rem (1+ (- n2 (max 1 n1))))
               out-fd))))
      (release-workers lease))))

(defun %emit-step-filename-wave (out-fd cur-sap fsap fline-len wlen delim
                                 wchunks sub-starts sub-ends sub-counts
                                 iov-sap lno target step)
  "Locate step target lines inside CUR-SAP[0..WLEN) using wave SUB-COUNTS and write
alternating gaps and filename records via writev(2). Returns (VALUES NEW-LNO NEW-TARGET ERRNO)."
  (declare (type fixnum out-fd fline-len wlen wchunks lno target step)
           (type sb-sys:system-area-pointer cur-sap fsap iov-sap)
           (type (unsigned-byte 8) delim)
           (type fixnum-vector sub-starts sub-ends sub-counts)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((max-iov 512)
        (iov-cnt 0)
        (pos 0)
        (cursor 0))
    (declare (type fixnum max-iov iov-cnt pos cursor))
    (flet ((flush-iov ()
             (when (plusp iov-cnt)
               (let ((werr (full-writev out-fd iov-sap iov-cnt)))
                 (when werr
                   (return-from %emit-step-filename-wave (values lno target werr))))
               (setf iov-cnt 0)))
           (push-iov (ptr nbytes)
             (declare (type sb-sys:system-area-pointer ptr)
                      (type fixnum nbytes))
             (let ((ioff (ash iov-cnt 4)))
               (declare (type fixnum ioff))
               (setf (sb-sys:sap-ref-sap iov-sap ioff) ptr
                     (sb-sys:sap-ref-64 iov-sap (+ ioff 8)) nbytes)
               (incf iov-cnt))))
      (declare (inline push-iov))
      (when (and (> wlen 0) (= lno target))
        (push-iov fsap fline-len)
        (incf target step))
      (loop while (< pos wlen)
            do (let ((need (- target lno)))
                 (declare (type fixnum need))
                 (multiple-value-bind (hit-pos rem)
                     (%locate-delim-in-wave cur-sap wchunks sub-starts sub-ends
                                            sub-counts delim pos need)
                   (declare (type fixnum hit-pos rem))
                   (cond
                     ((plusp rem)
                      (incf lno (- need rem))
                      (return))
                     ((< hit-pos wlen)
                      (when (> hit-pos cursor)
                        (push-iov (sb-sys:sap+ cur-sap cursor) (- hit-pos cursor)))
                      (push-iov fsap fline-len)
                      (when (>= iov-cnt (- max-iov 2))
                        (flush-iov))
                      (setf cursor hit-pos
                            pos hit-pos
                            lno target
                            target (+ target step)))
                     (t
                      (setf lno target)
                      (return))))))
      (when (> wlen cursor)
        (push-iov (sb-sys:sap+ cur-sap cursor) (- wlen cursor)))
      (flush-iov)
      (values lno target nil))))

(defstruct (step-pipe (:include wave-pipe) (:conc-name stp-) (:copier nil))
  "A wave pipe that writes the file name after every STEP lines from the
line TARGET on, with LNO the number of the line that the wave begins at.
FLINE holds the file name and the delimiter.  The workers of the wave that
is handled leave what they find in the CUR arrays, and those of the one
that is read in the NEXT ones."
  (fline (%wave-buffer 0) :type ub8-vector)
  (lno 1 :type fixnum)
  (target 1 :type fixnum)
  (step 1 :type fixnum)
  (cur-starts (%wave-array 0) :type fixnum-vector)
  (cur-ends (%wave-array 0) :type fixnum-vector)
  (cur-counts (%wave-array 0) :type fixnum-vector)
  (next-starts (%wave-array 0) :type fixnum-vector)
  (next-ends (%wave-array 0) :type fixnum-vector)
  (next-counts (%wave-array 0) :type fixnum-vector))

(defun %step-pipe-step (pipe out-fd iov-sap)
  "Handle the wave of PIPE that has been read: write it with the file names
between the lines, using the iovec at IOV-SAP, and start reading the next
wave.  Return nil to go on, or the values that end the executor: the exit
status, and after an error its kind and errno."
  (declare (type step-pipe pipe)
           (type fixnum out-fd)
           (type sb-sys:system-area-pointer iov-sap)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((rerr (%wp-wait pipe)))
    (when rerr
      (return-from %step-pipe-step (values +exit-fatal+ :read rerr))))
  (let* ((cur-sap (%wp-sap pipe (wp-cur-idx pipe)))
         (next-off (+ (wp-off pipe) (wp-cur-wlen pipe)))
         (next-wlen (if (< next-off (wp-size pipe))
                        (min (wp-wave-bytes pipe) (- (wp-size pipe) next-off))
                        0))
         (next-idx (- 1 (wp-cur-idx pipe)))
         (next-wchunks (if (plusp next-wlen)
                           (%wp-start pipe next-idx next-off next-wlen
                                      (stp-next-starts pipe)
                                      (stp-next-ends pipe)
                                      (stp-next-counts pipe))
                           0)))
    (declare (type fixnum next-off next-wlen next-idx next-wchunks))
    (multiple-value-bind (lno target werr)
        (sb-sys:with-pinned-objects ((stp-fline pipe))
          (%emit-step-filename-wave
           out-fd cur-sap (sb-sys:vector-sap (stp-fline pipe))
           (length (stp-fline pipe)) (wp-cur-wlen pipe) (wp-delim pipe)
           (wp-wchunks pipe) (stp-cur-starts pipe) (stp-cur-ends pipe)
           (stp-cur-counts pipe) iov-sap (stp-lno pipe) (stp-target pipe)
           (stp-step pipe)))
      (when werr
        (return-from %step-pipe-step (values +exit-fatal+ :write werr)))
      (setf (stp-lno pipe) lno
            (stp-target pipe) target))
    (when (zerop next-wlen)
      (return-from %step-pipe-step (values 0 nil nil)))
    (rotatef (stp-cur-starts pipe) (stp-next-starts pipe))
    (rotatef (stp-cur-ends pipe) (stp-next-ends pipe))
    (rotatef (stp-cur-counts pipe) (stp-next-counts pipe))
    (setf (wp-off pipe) next-off
          (wp-cur-wlen pipe) next-wlen
          (wp-wchunks pipe) next-wchunks
          (wp-cur-idx pipe) next-idx)
    nil))

(defun %step-pipe-run (pipe out-fd)
  "Run PIPE to its end, writing to OUT-FD.  Return the values of
%PROCESS-STEP-FILENAME-PREAD-PARALLEL."
  (declare (type step-pipe pipe)
           (type fixnum out-fd)
           ;; the iovec is made on the stack, and its SAP is boxed
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%with-wave-buffers (pipe)
    (sb-alien:with-alien ((iov (array sb-alien:unsigned-char #.(* 512 16))))
      (let ((iov-sap (sb-alien:alien-sap iov))
            (wlen0 (min (wp-wave-bytes pipe) (wp-size pipe))))
        (unwind-protect
             (progn
               (setf (wp-cur-wlen pipe) wlen0
                     (wp-wchunks pipe) (%wp-start pipe 0 0 wlen0
                                                  (stp-cur-starts pipe)
                                                  (stp-cur-ends pipe)
                                                  (stp-cur-counts pipe)))
               (loop (multiple-value-bind (status kind errno)
                         (%step-pipe-step pipe out-fd iov-sap)
                       (when status
                         (return (values status kind errno))))))
          (when (wp-in-flight pipe)
            (ignore-errors (wait-lease (wp-lease pipe)))))))))

(defun %process-step-filename-pread-parallel (in-fd out-fd size delim start step
                                              filename-bytes threads)
  "Print the file name FILENAME-BYTES after every STEP lines from the line
START on, between the lines of the file open as IN-FD, SIZE bytes long, with
DELIM ending a line, for the script start~step F when STEP is at least 16.
The file is read in waves by THREADS workers at most, in two buffers in turn,
and the output is written with writev(2).  Return the exit status, and after
an error its kind and errno, or nil three times if no workers are free."
  (declare (type fixnum in-fd out-fd size start step threads)
           (type (unsigned-byte 8) delim)
           (type ub8-vector filename-bytes)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((lease (checkout-workers (min 4 (max 1 threads)))))
    (unwind-protect
         (let ((k (lease-worker-count lease))
               (flen (length filename-bytes)))
           (declare (type fixnum k flen))
           (if (zerop k)
               (values nil nil nil)
               (let ((fline (%wave-buffer (1+ flen))))
                 (replace fline filename-bytes)
                 (setf (aref fline flen) delim)
                 (%step-pipe-run
                  (make-step-pipe :lease lease :k k :in-fd in-fd :size size
                                  :delim delim :wave-bytes (* 2 1024 1024)
                                  :buf0 (%wave-buffer (* 2 1024 1024))
                                  :buf1 (%wave-buffer (* 2 1024 1024))
                                  :sub-errs (%wave-array k)
                                  :fline fline
                                  :target (%next-step-line 1 start step)
                                  :step step
                                  :cur-starts (%wave-array k)
                                  :cur-ends (%wave-array k)
                                  :cur-counts (%wave-array k)
                                  :next-starts (%wave-array k)
                                  :next-ends (%wave-array k)
                                  :next-counts (%wave-array k))
                  out-fd))))
      (release-workers lease))))

(declaim (inline %fd-mode-and-size))
(defun %fd-mode-and-size (fd)
  "Return the mode and size of the open file FD, or NIL if fstat fails."
  (with-fd-status (st fd)
    (values (the fixnum (st-mode st)) (the fixnum (st-size st)))))

(defun %dispatch-read-all (program in-fd out-fd threads state last-file-p
                           filename)
  "Read all of IN-FD into memory, and run PROGRAM on it.  The other arguments
are those of PROCESS-FD-MMAP-OR-READ.  Return its values."
  (declare (type fixnum in-fd out-fd threads)
           ;; a SAP is boxed to call DISPATCH-PROGRAM
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (vec rerr) (read-all-fd in-fd)
    (if (null vec)
        (values +exit-fatal+ :read rerr)
        (sb-sys:with-pinned-objects (vec)
          (multiple-value-bind (rc werr)
              (dispatch-program program (sb-sys:vector-sap vec) (length vec)
                                out-fd
                                :threads threads
                                :state state
                                :last-file-p last-file-p
                                :filename filename)
            (values rc (when werr :write) werr))))))

(defun %dispatch-mapped (program in-fd out-fd size threads state last-file-p
                         filename partial-p)
  "Map the file open as IN-FD, SIZE bytes long, and run PROGRAM on it, or read
it into memory if it cannot be mapped.  PARTIAL-P is true for a program that
reads only some of the file.  The other arguments are those of
PROCESS-FD-MMAP-OR-READ.  Return its values."
  (declare (type fixnum in-fd out-fd size threads)
           ;; sb-posix:mmap returns boxed objects.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (>= size +parallel-min-size+) (not partial-p))
    (%posix-fadvise in-fd 0 0 +posix-fadv-sequential+))
  (let ((sap (handler-case (sb-posix:mmap (null-sap) size sb-posix:prot-read
                                          sb-posix:map-private in-fd 0)
               (sb-posix:syscall-error () nil))))
    (if (null sap)
        (%dispatch-read-all program in-fd out-fd threads state last-file-p
                            filename)
        (unwind-protect
             (progn
               (when (and (>= size +parallel-min-size+) (not partial-p))
                 (ignore-errors (%madvise sap size +madv-hugepage+)))
               (multiple-value-bind (rc werr)
                   (dispatch-program program sap size out-fd
                                     :threads threads
                                     :state state
                                     :last-file-p last-file-p
                                     :release-mmap-p (not partial-p)
                                     :in-fd in-fd
                                     :filename filename)
                 (values rc (when werr :write) werr)))
          (ignore-errors (sb-posix:munmap sap size))))))

(defun %early-parallel (rc kind err)
  "The values of %EARLY-EXIT for a parallel executor that returned RC, KIND and
ERR: those, or :CONTINUE if it had no workers to run on."
  (if rc
      (values rc kind err)
      :continue))

(defun %early-quit-line (program in-fd out-fd size threads)
  "The values of %EARLY-EXIT for the quit-line kernel of PROGRAM."
  (declare (type fixnum in-fd out-fd size threads))
  (destructuring-bind (limit before-p exit-code)
      (sed-program-fast-data program)
    (declare (ignore before-p)
             (type fixnum limit exit-code))
    (let ((delim (sed-program-line-delim program)))
      (cond ((/= exit-code 0)
             :continue)
            ((or (sed-program-quiet-p program) (<= limit 0))
             (values 0 nil nil))
            ((or (<= threads 1) (< size +parallel-min-size+) (<= limit 4096))
             (%process-head-or-quit-fd in-fd out-fd delim 1 limit nil))
            (t
             (multiple-value-call #'%early-parallel
               (%process-head-or-quit-pread-parallel
                in-fd out-fd size delim 1 limit (min 4 threads))))))))

(defun %early-head (program in-fd out-fd size threads)
  "The values of %EARLY-EXIT for the head kernel of PROGRAM."
  (declare (type fixnum in-fd out-fd size threads))
  (let* ((fdata (sed-program-fast-data program))
         (n1 (car fdata))
         (n2 (cdr fdata))
         (delim (sed-program-line-delim program)))
    (declare (type fixnum n1 n2))
    (if (or (<= threads 1) (< size +parallel-min-size+) (<= n2 4096))
        (%process-head-or-quit-fd in-fd out-fd delim n1 n2 nil)
        (multiple-value-call #'%early-parallel
          (%process-head-or-quit-pread-parallel
           in-fd out-fd size delim n1 n2 (min 4 threads))))))

(defun %early-pread-write (program in-fd out-fd size)
  "The values of %EARLY-EXIT for the tail, head-and-tail and trim-lines
kernels of PROGRAM, which are written from the end of the file."
  (declare (type fixnum in-fd out-fd size))
  (let ((fdata (sed-program-fast-data program))
        (delim (sed-program-line-delim program)))
    (multiple-value-bind (done werr)
        (ecase (sed-program-fast-kind program)
          (:tail
           (%write-tail-pread in-fd size delim out-fd))
          (:head-tail
           (%write-head-tail-pread in-fd size delim out-fd))
          (:trim-lines
           (%trim-lines-cfr in-fd size delim (car fdata) (cdr fdata) out-fd)))
      (if done
          (values (if werr +exit-fatal+ 0) (when werr :write) werr)
          :continue))))

(defun %early-exit (program in-fd out-fd size threads filename)
  "Run the kernel of PROGRAM that reads only some of the file open as IN-FD,
SIZE bytes long, if there is one that applies.  Return its values, or
:CONTINUE if the whole file is to be mapped.  The other arguments are those
of PROCESS-FD-MMAP-OR-READ."
  (declare (type fixnum in-fd out-fd size threads))
  (case (sed-program-fast-kind program)
    ((:tail :head-tail :trim-lines)
     (%early-pread-write program in-fd out-fd size))
    (:head
     (%early-head program in-fd out-fd size threads))
    (:quit-line
     (%early-quit-line program in-fd out-fd size threads))
    (:step-filename
     (let ((fdata (sed-program-fast-data program)))
       (if (and (> threads 1)
                (>= size +parallel-min-size+)
                (not (sed-program-quiet-p program))
                (>= (the fixnum (cdr fdata)) 16))
           (multiple-value-call #'%early-parallel
             (%process-step-filename-pread-parallel
              in-fd out-fd size (sed-program-line-delim program)
              (car fdata) (cdr fdata) (string-bytes filename)
              (min 4 threads)))
           :continue)))
    (t
     :continue)))

(defun %process-regular-file (program in-fd out-fd size threads state
                              last-file-p filename)
  "Process the regular file open as IN-FD, SIZE bytes long.  The other
arguments are those of PROCESS-FD-MMAP-OR-READ.  Return its values."
  (declare (type fixnum in-fd out-fd size threads))
  (let ((partial-p (member (sed-program-fast-kind program)
                           '(:head :tail :head-tail :trim-lines
                             :quit-line :quit-regex))))
    (if (zerop size)
        (values 0 nil nil)
        (multiple-value-bind (rc kind err)
            (if (and (null state) last-file-p)
                (%early-exit program in-fd out-fd size threads filename)
                :continue)
          (if (eq rc :continue)
              (%dispatch-mapped program in-fd out-fd size threads state
                                last-file-p filename partial-p)
              (values rc kind err))))))

(defun process-fd-mmap-or-read (program in-fd out-fd
                                &key (threads (min 8 (ncpus)))
                                     state (last-file-p t) unbuffered
                                     (filename "-"))
  "Process open input descriptor IN-FD with PROGRAM writing to OUT-FD.
Uses bounded pread/read for early-exit fast paths, zero-copy mmap for regular
files, and streaming read(2) for pipes/stdin.
Returns (VALUES EXIT-STATUS KIND ERRNO)."
  (declare (type sed-program program)
           (type fixnum in-fd out-fd threads))
  (multiple-value-bind (mode size) (%fd-mode-and-size in-fd)
    (cond
      ((null mode)
       (values +exit-bad-input+ :read (errno)))
      ((= (logand mode +s-ifmt+) +s-ifreg+)
       (%process-regular-file program in-fd out-fd size threads state
                              last-file-p filename))
      ((sed-program-fast-subst program)
       (%process-fd-streaming-fast (sed-program-fast-subst program) in-fd
                                   out-fd :unbuffered unbuffered))
      (t
       (%dispatch-read-all program in-fd out-fd threads state last-file-p
                           filename)))))
;;; Programmatic / REPL API

(defun compile-script (script &key regexp-extended posix quiet
                                   (line-length 70) (utf8 (utf8-locale-p))
                                   sandbox null-data)
  "Compile sed SCRIPT (string or list of (:expr . str) / (:file . path) pairs)
into a SED-PROGRAM."
  ;; Public REPL API accepts arbitrary Lisp string/list inputs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (compile-sed-program script
                       :dialect (if regexp-extended :ere :bre)
                       :posix posix
                       :quiet quiet
                       :line-length line-length
                       :utf8 utf8
                       :sandbox sandbox
                       :line-delim (if null-data 0 10)))

(defun %program-for-repl (script regexp-extended posix quiet line-length
                          utf8 sandbox null-data)
  (if (typep script 'sed-program)
      script
      (compile-script script
                      :regexp-extended regexp-extended
                      :posix posix
                      :quiet quiet
                      :line-length line-length
                      :utf8 utf8
                      :sandbox sandbox
                      :null-data null-data)))

(defun sed-string (script input &key quiet debug regexp-extended posix
                                     (line-length 70) separate null-data
                                     (utf8 (utf8-locale-p)))
  "Apply sed SCRIPT (string or compiled SED-PROGRAM) to in-memory string or
UB8-VECTOR INPUT and return the transformed string (or UB8-VECTOR when INPUT
was an octet vector)."
  (declare (ignore debug separate))
  ;; Public REPL API handles strings and byte vectors.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((prog (%program-for-repl script regexp-extended posix quiet
                                  line-length utf8 nil null-data))
         (octets (etypecase input
                   (ub8-vector input)
                   ((vector (unsigned-byte 8))
                    (coerce input 'ub8-vector))
                   (string
                    (if utf8 (to-octets input) (string-bytes input)))))
         (len (length octets))
         (out-bytes
           (sb-sys:with-pinned-objects (octets)
             (let ((sap (sb-sys:vector-sap octets)))
               (if (sed-program-fast-subst prog)
                   (sed-subst-sap-to-slab (sed-program-fast-subst prog) sap len)
                   (let ((slab (make-out-slab
                                :buf (make-array (max 256 len)
                                                 :element-type '(unsigned-byte 8)))))
                     (interpret-program prog sap len slab)
                     (subseq (slab-buf slab) 0 (slab-len slab))))))))
    (if (stringp input)
        (sb-ext:octets-to-string out-bytes
                                 :external-format (if utf8
                                                      '(:utf-8 :replacement #\?)
                                                      :latin-1))
        out-bytes)))

;;; api.cl ends here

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
      (let ((sap (sb-sys:vector-sap buf)))
        (loop
          (let ((n (%read fd sap 65536)))
            (declare (type fixnum n))
            (cond ((> n 0)
                   (push (subseq buf 0 n) chunks)
                   (incf total n))
                  ((= n 0) (return))
                  ((/= (errno) sb-posix:eintr)
                   (return-from read-all-fd (values nil (errno)))))))))
    (let ((all (make-array total :element-type '(unsigned-byte 8)))
          (pos total))
      (declare (type fixnum pos))
      (dolist (chunk chunks (values all nil))
        (decf pos (length (the ub8-vector chunk)))
        (replace all (the ub8-vector chunk) :start1 pos)))))

(defun %process-fd-streaming-fast (spec in-fd out-fd &key unbuffered)
  "Stream IN-FD through fast SUBST-SPEC in bounded chunks without full buffering.
Returns (VALUES EXIT-STATUS KIND ERRNO)."
  (declare (type subst-spec spec)
           (type fixnum in-fd out-fd))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((read-sz (if unbuffered 4096 (* 256 1024)))
         (delim (sspec-line-delim spec))
         (buf (make-array (* 2 read-sz) :element-type '(unsigned-byte 8)))
         (valid 0)
         (slab (make-out-slab :buf (make-array (* 2 read-sz)
                                               :element-type '(unsigned-byte 8))))
         (regs (if (sspec-regex-p spec)
                   (make-regexp-registers (sspec-regexp spec))
                   (make-array 2 :element-type 'fixnum :initial-element -1))))
    (flet ((ensure-buf (need)
             (when (> need (length buf))
               (let ((nb (make-array (max need (* 2 (length buf)))
                                     :element-type '(unsigned-byte 8))))
                 (when (plusp valid)
                   (replace nb buf :end2 valid))
                 (setf buf nb))))
           (flush-slab ()
             (let ((slen (slab-len slab)))
               (when (plusp slen)
                 (sb-sys:with-pinned-objects ((slab-buf slab))
                   (let ((werr (full-write out-fd (sb-sys:vector-sap (slab-buf slab)) slen)))
                     (when werr (return-from flush-slab werr))))
                 (setf (slab-len slab) 0)))
             nil))
      (loop
        (ensure-buf (+ valid read-sz))
        (let ((n 0))
          (sb-sys:with-pinned-objects (buf)
            (setf n (%read in-fd (sb-sys:sap+ (sb-sys:vector-sap buf) valid) read-sz)))
          (cond
            ((> n 0)
             (incf valid n)
             (let ((cut -1))
               (sb-sys:with-pinned-objects (buf)
                 (let ((sap (sb-sys:vector-sap buf)))
                   (setf cut (simd-find-u8-sap-backward sap 0 valid delim))
                   (when (>= cut 0)
                     (let ((prefix (1+ cut)))
                       (sed-subst-chunk spec sap 0 prefix slab regs)
                       (let ((werr (flush-slab)))
                         (when werr
                           (return-from %process-fd-streaming-fast
                             (values +exit-fatal+ :write werr))))
                       (let ((rem (- valid prefix)))
                         (when (plusp rem)
                           (replace buf buf :start2 prefix :end2 valid))
                         (setf valid rem))))))))
            ((= n 0)
             (when (plusp valid)
               (sb-sys:with-pinned-objects (buf)
                 (sed-subst-chunk spec (sb-sys:vector-sap buf) 0 valid slab regs))
               (let ((werr (flush-slab)))
                 (when werr
                   (return-from %process-fd-streaming-fast
                     (values +exit-fatal+ :write werr)))))
             (return-from %process-fd-streaming-fast (values 0 nil nil)))
            ((/= (errno) sb-posix:eintr)
             (return-from %process-fd-streaming-fast
               (values +exit-fatal+ :read (errno))))))))))

(defun execute-program-on-sap (program sap len out-fd
                               &key (threads (min 8 (ncpus)))
                                    state (last-file-p t)
                                    release-mmap-p
                                    in-fd
                                    (filename "-"))
  "Execute SED-PROGRAM over SAP[0..LEN) writing output to OUT-FD.
Returns (VALUES EXIT-STATUS WRITE-ERRNO QUIT-P)."
  (declare (type sed-program program)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd threads))
  ;; Dispatches fast-path parallel kernels or general VM.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((fkind (sed-program-fast-kind program))
         (fdata (sed-program-fast-data program))
         (single-stream-p (and (null state) last-file-p)))
    (case fkind
      (:subst
       (let ((werr (sed-subst-sap-parallel (the subst-spec fdata) sap len out-fd
                                           :threads threads
                                           :release-mmap-p release-mmap-p)))
         (values (if werr +exit-fatal+ 0) werr nil)))
      (:filter
       (let ((werr (sed-filter-sap-parallel (getf fdata :regexp)
                                            (getf fdata :keep-matching-p)
                                            sap len out-fd
                                            :threads threads
                                            :release-mmap-p release-mmap-p)))
         (values (if werr +exit-fatal+ 0) werr nil)))
      (:translit
       (let ((werr (sed-translit-sap-parallel sap len
                                              (sed-program-line-delim program)
                                              (yspec-lut fdata)
                                              (yspec-contiguous-p fdata)
                                              (yspec-range-lo fdata)
                                              (yspec-range-hi fdata)
                                              (yspec-range-delta fdata)
                                              out-fd
                                              :threads threads
                                              :release-mmap-p release-mmap-p)))
         (values (if werr +exit-fatal+ 0) werr nil)))
      (:head
       (if single-stream-p
           (let ((werr (sed-head-sap sap len (sed-program-line-delim program)
                                     (car fdata) (cdr fdata) out-fd
                                     :threads threads
                                     :release-mmap-p release-mmap-p
                                     :in-fd in-fd)))
             (values (if werr +exit-fatal+ 0) werr nil))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:tail
       (if single-stream-p
           (let ((werr (sed-tail-sap sap len (sed-program-line-delim program) out-fd)))
             (values (if werr +exit-fatal+ 0) werr nil))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:head-tail
       (if single-stream-p
           (let ((werr (sed-head-sap sap len (sed-program-line-delim program)
                                     1 1 out-fd
                                     :threads threads
                                     :release-mmap-p release-mmap-p)))
             (unless werr
               (setf werr (sed-tail-sap sap len (sed-program-line-delim program) out-fd)))
             (values (if werr +exit-fatal+ 0) werr nil))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:trim-lines
       (if single-stream-p
           (destructuring-bind (skip-head . drop-tail-p) fdata
             (let ((werr (sed-trim-lines-sap sap len (sed-program-line-delim program)
                                             skip-head drop-tail-p out-fd
                                             :threads threads
                                             :release-mmap-p release-mmap-p
                                             :in-fd in-fd)))
               (values (if werr +exit-fatal+ 0) werr nil)))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:not-last-subst
       (if single-stream-p
           (let ((werr (sed-not-last-subst-sap fdata sap len out-fd
                                               :threads threads
                                               :last-file-p last-file-p
                                               :release-mmap-p release-mmap-p)))
             (values (if werr +exit-fatal+ 0) werr nil))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:quit-line
       (if single-stream-p
           (destructuring-bind (limit before-p exit-code) fdata
             (let* ((delim (sed-program-line-delim program))
                    (werr (unless (or (sed-program-quiet-p program) (<= limit 0))
                            (sed-head-sap sap len delim 1 limit out-fd
                                          :threads threads
                                          :release-mmap-p release-mmap-p
                                          :in-fd in-fd)))
                    (hit-p (cond
                             (werr nil)
                             ((zerop exit-code) t)
                             (t
                              (let ((ln (if before-p (1+ limit) limit)))
                                (< (sed-resolve-line-bounds-sap
                                    sap len delim ln ln
                                    :threads threads
                                    :release-mmap-p release-mmap-p)
                                   len))))))
               (values (if werr +exit-fatal+ (if hit-p exit-code 0))
                       werr hit-p)))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:quit-regex
       (if single-stream-p
           (destructuring-bind (re before-p exit-code) fdata
             (multiple-value-bind (werr matched-p)
                 (sed-quit-regex-sap re sap len out-fd
                                     :threads threads
                                     :quiet-p (sed-program-quiet-p program)
                                     :quit-before-p before-p
                                     :release-mmap-p release-mmap-p)
               (values (if werr +exit-fatal+ (if matched-p exit-code 0))
                       werr matched-p)))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:step-print
       (if single-stream-p
           (destructuring-bind (start . step) fdata
             (let ((werr (sed-step-sap sap len (sed-program-line-delim program)
                                       start step out-fd
                                       :threads threads
                                       :release-mmap-p release-mmap-p)))
               (values (if werr +exit-fatal+ 0) werr nil)))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:step-filename
       (if single-stream-p
           (destructuring-bind (start . step) fdata
             (let ((werr (sed-step-sap sap len (sed-program-line-delim program)
                                       start step out-fd
                                       :threads threads
                                       :filename-bytes (string-bytes filename)
                                       :quiet-p (sed-program-quiet-p program)
                                       :release-mmap-p release-mmap-p)))
               (values (if werr +exit-fatal+ 0) werr nil)))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:range-subst
       (if single-stream-p
           (let ((werr (sed-range-subst-sap (getf fdata :spec) sap len
                                            (getf fdata :start-line)
                                            (getf fdata :end-line)
                                            out-fd
                                            :threads threads
                                            :release-mmap-p release-mmap-p)))
             (values (if werr +exit-fatal+ 0) werr nil))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:filter-write
       (if single-stream-p
           (destructuring-bind (re neg wpath) fdata
             (let ((werr (sed-filter-write-sap re neg (sed-program-quiet-p program)
                                               wpath sap len out-fd
                                               :threads threads
                                               :release-mmap-p release-mmap-p)))
               (values (if werr +exit-fatal+ 0) werr nil)))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:subst-write
       (if single-stream-p
           (let ((werr (sed-subst-write-sap (the subst-spec fdata) sap len out-fd
                                            :threads threads
                                            :release-mmap-p release-mmap-p)))
             (values (if werr +exit-fatal+ 0) werr nil))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:regex-range-subst
       (if single-stream-p
           (destructuring-bind (re1 re2 neg spec) fdata
             (let ((werr (sed-regex-range-subst-sap re1 re2 neg spec sap len out-fd
                                                    :threads threads
                                                    :release-mmap-p release-mmap-p)))
               (values (if werr +exit-fatal+ 0) werr nil)))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (:regex-range-filter
       (if single-stream-p
           (destructuring-bind (re1 re2 keep-active) fdata
             (let ((werr (sed-regex-range-filter-sap re1 re2 keep-active sap len out-fd
                                                     :threads threads
                                                     :release-mmap-p release-mmap-p)))
               (values (if werr +exit-fatal+ 0) werr nil)))
           (%execute-general-vm program sap len out-fd state last-file-p
                                release-mmap-p filename)))
      (t
       (%execute-general-vm program sap len out-fd state last-file-p
                            release-mmap-p filename)))))

(defun %execute-general-vm (program sap len out-fd state last-file-p
                            &optional release-mmap-p (filename "-"))
  (declare (type sed-program program)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len out-fd)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((slab (make-out-slab :buf (make-array (max 4096 (min (* 2 1024 1024) len))
                                              :element-type '(unsigned-byte 8)))))
    (multiple-value-bind (rc next-line quit-p werr0)
        (run-program-on-sap program sap len slab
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
      (let ((sap (sb-sys:vector-sap buf)))
        (loop while (< done max-bytes)
              do (let ((n (%pread fd (sb-sys:sap+ sap done)
                                  (- max-bytes done)
                                  (+ offset done))))
                   (declare (type fixnum n))
                   (cond ((> n 0) (incf done n))
                         ((= n 0) (return))
                         ((/= (errno) sb-posix:eintr)
                          (return-from %pread-all (values done (errno)))))))))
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
            (cond
              ((or (>= prev 0) (zerop off))
               (let ((start (if (< prev 0) 0 (1+ prev))))
                 (declare (type fixnum start))
                 (values t (if (> got start)
                               (full-write out-fd (sb-sys:sap+ sap start) (- got start))
                               nil))))
              (t
               (values nil nil)))))))))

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
      (let ((sap (sb-sys:vector-sap buf)))
        (loop
          (let ((n (%read in-fd sap buf-sz)))
            (declare (type fixnum n))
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
                 (values +exit-fatal+ :read (errno)))))))))))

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
  (let ((wlen (aref sub-ends (1- wchunks))))
    (declare (type fixnum wlen))
    (loop for j of-type fixnum from 0 below wchunks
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
          finally (return (values wlen rem)))))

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

(defun %process-head-or-quit-pread-parallel (in-fd out-fd size delim n1 n2 threads)
  "Double-buffered parallel pread(2) + SIMD count executor for N1,N2p / LIMITq.
Reads 512 KiB sub-blocks per worker (2 MiB waves across 4 workers, 4 MiB total buffer)
overlapped with caller-thread writes, stopping cleanly at line N2.
Returns (VALUES EXIT-STATUS KIND ERRNO), or (VALUES NIL NIL NIL) when no workers are free."
  (declare (type fixnum in-fd out-fd size n1 n2 threads)
           (type (unsigned-byte 8) delim)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((lease (checkout-workers (min 4 (max 1 threads)))))
    (unwind-protect
         (let ((k (lease-worker-count lease)))
           (declare (type fixnum k))
           (when (zerop k)
             (return-from %process-head-or-quit-pread-parallel (values nil nil nil)))
           (let* ((blk (* 512 1024))
                  (wave-bytes (the fixnum (* k blk)))
                  (buf0 (make-array wave-bytes :element-type '(unsigned-byte 8)))
                  (buf1 (make-array wave-bytes :element-type '(unsigned-byte 8)))
                  (sub-starts (make-array k :element-type 'fixnum :initial-element 0))
                  (sub-ends (make-array k :element-type 'fixnum :initial-element 0))
                  (sub-counts (make-array k :element-type 'fixnum :initial-element 0))
                  (sub-errs (make-array k :element-type 'fixnum :initial-element 0))
                  (skip-rem (max 0 (1- n1)))
                  (take-rem (1+ (- n2 (max 1 n1))))
                  (off 0)
                  (cur-idx 0)
                  (in-flight nil))
             (declare (type fixnum blk wave-bytes skip-rem take-rem off cur-idx)
                      (type ub8-vector buf0 buf1)
                      (type fixnum-vector sub-starts sub-ends sub-counts sub-errs))
             (when (<= take-rem 0)
               (return-from %process-head-or-quit-pread-parallel (values 0 nil nil)))
             (sb-sys:with-pinned-objects (buf0 buf1)
               (let ((sap0 (sb-sys:vector-sap buf0))
                     (sap1 (sb-sys:vector-sap buf1)))
                 (unwind-protect
                      (let* ((wlen0 (min wave-bytes size))
                             (wchunks (%dispatch-pread-count-wave
                                       lease in-fd sap0 0 wlen0 delim k
                                       sub-starts sub-ends sub-counts sub-errs))
                             (cur-wlen wlen0))
                        (declare (type fixnum wlen0 wchunks cur-wlen))
                        (setf in-flight t)
                        (loop
                          (let ((rerr (%finish-pread-count-wave lease wchunks sub-errs)))
                            (setf in-flight nil)
                            (when rerr
                              (return-from %process-head-or-quit-pread-parallel
                                (values +exit-fatal+ :read rerr))))
                          (let ((cur-sap (if (zerop cur-idx) sap0 sap1))
                                (next-off (+ off cur-wlen)))
                            (declare (type fixnum next-off))
                            (multiple-value-bind (start-pos end-pos nskip ntake)
                                (%head-wave-bounds cur-sap wchunks sub-starts sub-ends
                                                   sub-counts delim cur-wlen skip-rem take-rem)
                              (declare (type fixnum start-pos end-pos nskip ntake))
                              (setf skip-rem nskip
                                    take-rem ntake)
                              (let ((next-wlen (if (and (plusp take-rem) (< next-off size))
                                                   (min wave-bytes (- size next-off))
                                                   0))
                                    (next-wchunks 0)
                                    (next-idx (- 1 cur-idx)))
                                (declare (type fixnum next-wlen next-wchunks next-idx))
                                (when (plusp next-wlen)
                                  (setf next-wchunks
                                        (%dispatch-pread-count-wave
                                         lease in-fd (if (zerop next-idx) sap0 sap1)
                                         next-off next-wlen delim k
                                         sub-starts sub-ends sub-counts sub-errs)
                                        in-flight t))
                                (when (and (zerop skip-rem) (> end-pos start-pos))
                                  (let ((werr (full-write out-fd (sb-sys:sap+ cur-sap start-pos)
                                                          (- end-pos start-pos))))
                                    (when werr
                                      (return-from %process-head-or-quit-pread-parallel
                                        (values +exit-fatal+ :write werr)))))
                                (when (zerop next-wlen)
                                  (return-from %process-head-or-quit-pread-parallel
                                    (values 0 nil nil)))
                                (setf off next-off
                                      cur-wlen next-wlen
                                      wchunks next-wchunks
                                      cur-idx next-idx))))))
                   (when in-flight
                     (ignore-errors (wait-lease lease))))))))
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
               (let ((werr (%full-writev out-fd iov-sap iov-cnt)))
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

(defun %process-step-filename-pread-parallel (in-fd out-fd size delim start step
                                              filename-bytes threads)
  "Double-buffered parallel pread(2) + SIMD count + writev executor for non-quiet
`start~step F` when STEP >= 16. Returns (VALUES EXIT-STATUS KIND ERRNO) or (VALUES NIL NIL NIL)
when no pool workers are free."
  (declare (type fixnum in-fd out-fd size start step threads)
           (type (unsigned-byte 8) delim)
           (type ub8-vector filename-bytes)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((lease (checkout-workers (min 4 (max 1 threads)))))
    (unwind-protect
         (let ((k (lease-worker-count lease)))
           (declare (type fixnum k))
           (when (zerop k)
             (return-from %process-step-filename-pread-parallel (values nil nil nil)))
           (let* ((flen (length filename-bytes))
                  (fline (make-array (1+ flen) :element-type '(unsigned-byte 8)))
                  (fline-len (1+ flen))
                  (wave-bytes (* 2 1024 1024))
                  (buf0 (make-array wave-bytes :element-type '(unsigned-byte 8)))
                  (buf1 (make-array wave-bytes :element-type '(unsigned-byte 8)))
                  (sub-errs (make-array k :element-type 'fixnum :initial-element 0))
                  (lno 1)
                  (target (%next-step-line 1 start step))
                  (off 0)
                  (cur-idx 0)
                  (in-flight nil))
             (declare (type fixnum flen fline-len wave-bytes lno target off cur-idx)
                      (type ub8-vector fline buf0 buf1)
                      (type fixnum-vector sub-errs))
             (replace fline filename-bytes)
             (setf (aref fline flen) delim)
             (sb-sys:with-pinned-objects (fline buf0 buf1)
               (let ((fsap (sb-sys:vector-sap fline))
                     (sap0 (sb-sys:vector-sap buf0))
                     (sap1 (sb-sys:vector-sap buf1)))
                 (sb-alien:with-alien ((iov (array sb-alien:unsigned-char #.(* 512 16))))
                   (let ((iov-sap (sb-alien:alien-sap iov)))
                     (unwind-protect
                          (let* ((wlen0 (min wave-bytes size))
                                 (cur-starts (make-array k :element-type 'fixnum :initial-element 0))
                                 (cur-ends (make-array k :element-type 'fixnum :initial-element 0))
                                 (cur-counts (make-array k :element-type 'fixnum :initial-element 0))
                                 (next-starts (make-array k :element-type 'fixnum :initial-element 0))
                                 (next-ends (make-array k :element-type 'fixnum :initial-element 0))
                                 (next-counts (make-array k :element-type 'fixnum :initial-element 0))
                                 (wchunks (%dispatch-pread-count-wave
                                           lease in-fd sap0 0 wlen0 delim k
                                           cur-starts cur-ends cur-counts sub-errs))
                                 (cur-wlen wlen0))
                            (declare (type fixnum wlen0 wchunks cur-wlen)
                                     (type fixnum-vector cur-starts cur-ends cur-counts
                                           next-starts next-ends next-counts))
                            (setf in-flight t)
                            (loop
                              (let ((rerr (%finish-pread-count-wave lease wchunks sub-errs)))
                                (setf in-flight nil)
                                (when rerr
                                  (return-from %process-step-filename-pread-parallel
                                    (values +exit-fatal+ :read rerr))))
                              (let* ((cur-sap (if (zerop cur-idx) sap0 sap1))
                                     (next-off (+ off cur-wlen))
                                     (next-wlen (if (< next-off size)
                                                    (min wave-bytes (- size next-off))
                                                    0))
                                     (next-wchunks 0)
                                     (next-idx (- 1 cur-idx)))
                                (declare (type fixnum next-off next-wlen next-wchunks next-idx))
                                (when (plusp next-wlen)
                                  (setf next-wchunks
                                        (%dispatch-pread-count-wave
                                         lease in-fd (if (zerop next-idx) sap0 sap1)
                                         next-off next-wlen delim k
                                         next-starts next-ends next-counts sub-errs)
                                        in-flight t))
                                (multiple-value-bind (nl nt werr)
                                    (%emit-step-filename-wave
                                     out-fd cur-sap fsap fline-len cur-wlen delim
                                     wchunks cur-starts cur-ends cur-counts
                                     iov-sap lno target step)
                                  (when werr
                                    (return-from %process-step-filename-pread-parallel
                                      (values +exit-fatal+ :write werr)))
                                  (setf lno nl
                                        target nt))
                                (when (zerop next-wlen)
                                  (return-from %process-step-filename-pread-parallel
                                    (values 0 nil nil)))
                                (rotatef cur-starts next-starts)
                                (rotatef cur-ends next-ends)
                                (rotatef cur-counts next-counts)
                                (setf off next-off
                                      cur-wlen next-wlen
                                      wchunks next-wchunks
                                      cur-idx next-idx))))
                       (when in-flight
                         (ignore-errors (wait-lease lease))))))))))
      (release-workers lease))))

(declaim (inline %fd-mode-and-size))
(defun %fd-mode-and-size (fd)
  "Return the mode and size of the open file FD, or NIL if fstat fails."
  (with-fd-status (st fd)
    (values (the fixnum (st-mode st)) (the fixnum (st-size st)))))

(defun process-fd-mmap-or-read (program in-fd out-fd
                                &key (threads (min 8 (ncpus)))
                                     state (last-file-p t) unbuffered
                                     (filename "-"))
  "Process open input descriptor IN-FD with PROGRAM writing to OUT-FD.
Uses bounded pread/read for early-exit fast paths, zero-copy mmap for regular files,
and streaming read(2) for pipes/stdin.
Returns (VALUES EXIT-STATUS KIND ERRNO)."
  (declare (type sed-program program)
           (type fixnum in-fd out-fd threads))
  ;; sb-posix:mmap returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (mode size) (%fd-mode-and-size in-fd)
    (unless mode
      (return-from process-fd-mmap-or-read
        (values +exit-bad-input+ :read (errno))))
    (cond
      ((= (logand mode +s-ifmt+) +s-ifreg+)
       (let* ((fkind (sed-program-fast-kind program))
              (fdata (sed-program-fast-data program))
              (delim (sed-program-line-delim program))
              (single-stream-p (and (null state) last-file-p))
              (partial-p (member fkind '(:head :tail :head-tail :trim-lines
                                         :quit-line :quit-regex))))
         (when (zerop size)
           (return-from process-fd-mmap-or-read (values 0 nil nil)))
         (when single-stream-p
           (case fkind
             (:tail
              (multiple-value-bind (done werr)
                  (%write-tail-pread in-fd size delim out-fd)
                (when done
                  (return-from process-fd-mmap-or-read
                    (values (if werr +exit-fatal+ 0) (when werr :write) werr)))))
             (:head-tail
              (multiple-value-bind (done werr)
                  (%write-head-tail-pread in-fd size delim out-fd)
                (when done
                  (return-from process-fd-mmap-or-read
                    (values (if werr +exit-fatal+ 0) (when werr :write) werr)))))
             (:trim-lines
              (multiple-value-bind (done werr)
                  (%trim-lines-cfr in-fd size delim (car fdata) (cdr fdata) out-fd)
                (when done
                  (return-from process-fd-mmap-or-read
                    (values (if werr +exit-fatal+ 0) (when werr :write) werr)))))
             (:head
              (if (or (<= threads 1) (< size +parallel-min-size+) (<= (cdr fdata) 4096))
                  (return-from process-fd-mmap-or-read
                    (%process-head-or-quit-fd in-fd out-fd delim
                                              (car fdata) (cdr fdata) nil))
                  (multiple-value-bind (rc kind err)
                      (%process-head-or-quit-pread-parallel in-fd out-fd size delim
                                                            (car fdata) (cdr fdata)
                                                            (min 4 threads))
                    (when rc
                      (return-from process-fd-mmap-or-read (values rc kind err))))))
             (:quit-line
              (destructuring-bind (limit before-p exit-code) fdata
                (declare (ignore before-p))
                (when (zerop exit-code)
                  (cond
                    ((or (sed-program-quiet-p program) (<= limit 0))
                     (return-from process-fd-mmap-or-read (values 0 nil nil)))
                    ((or (<= threads 1) (< size +parallel-min-size+) (<= limit 4096))
                     (return-from process-fd-mmap-or-read
                       (%process-head-or-quit-fd in-fd out-fd delim
                                                 1 limit nil)))
                    (t
                     (multiple-value-bind (rc kind err)
                         (%process-head-or-quit-pread-parallel in-fd out-fd size delim
                                                               1 limit (min 4 threads))
                       (when rc
                         (return-from process-fd-mmap-or-read (values rc kind err)))))))))
             (:step-filename
              (when (and (> threads 1)
                         (>= size +parallel-min-size+)
                         (not (sed-program-quiet-p program))
                         (>= (cdr fdata) 16))
                (multiple-value-bind (rc kind err)
                    (%process-step-filename-pread-parallel
                     in-fd out-fd size delim (car fdata) (cdr fdata)
                     (string-bytes filename) (min 4 threads))
                  (when rc
                    (return-from process-fd-mmap-or-read (values rc kind err))))))))
         (when (and (>= size +parallel-min-size+) (not partial-p))
           (%posix-fadvise in-fd 0 0 +posix-fadv-sequential+))
         (let ((sap (handler-case
                        (sb-posix:mmap (null-sap) size sb-posix:prot-read
                                       sb-posix:map-private in-fd 0)
                      (sb-posix:syscall-error () nil))))
           (if sap
               (unwind-protect
                    (progn
                      (when (and (>= size +parallel-min-size+) (not partial-p))
                        (ignore-errors
                          (%madvise sap size +madv-hugepage+)))
                      (multiple-value-bind (rc werr)
                          (execute-program-on-sap program sap size out-fd
                                                  :threads threads
                                                  :state state
                                                  :last-file-p last-file-p
                                                  :release-mmap-p (not partial-p)
                                                  :in-fd in-fd
                                                  :filename filename)
                        (values rc (when werr :write) werr)))
                 (ignore-errors (sb-posix:munmap sap size)))
               (multiple-value-bind (vec rerr) (read-all-fd in-fd)
                 (unless vec
                   (return-from process-fd-mmap-or-read
                     (values +exit-fatal+ :read rerr)))
                 (sb-sys:with-pinned-objects (vec)
                   (multiple-value-bind (rc werr)
                       (execute-program-on-sap program (sb-sys:vector-sap vec)
                                               (length vec) out-fd
                                               :threads threads
                                               :state state
                                               :last-file-p last-file-p
                                               :filename filename)
                     (values rc (when werr :write) werr))))))))
      ((sed-program-fast-subst program)
       (%process-fd-streaming-fast (sed-program-fast-subst program) in-fd out-fd
                                   :unbuffered unbuffered))
      (t
       (multiple-value-bind (vec rerr) (read-all-fd in-fd)
         (unless vec
           (return-from process-fd-mmap-or-read
             (values +exit-fatal+ :read rerr)))
         (sb-sys:with-pinned-objects (vec)
           (multiple-value-bind (rc werr)
               (execute-program-on-sap program (sb-sys:vector-sap vec)
                                       (length vec) out-fd
                                       :threads threads
                                       :state state
                                       :last-file-p last-file-p
                                       :filename filename)
             (values rc (when werr :write) werr))))))))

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
                     (run-program-on-sap prog sap len slab)
                     (subseq (slab-buf slab) 0 (slab-len slab))))))))
    (if (stringp input)
        (sb-ext:octets-to-string out-bytes
                                 :external-format (if utf8
                                                      '(:utf-8 :replacement #\?)
                                                      :latin-1))
        out-bytes)))

(defun sed (script-or-files &key expressions files quiet debug
                                 follow-symlinks in-place
                                 (line-length 70) posix binary
                                 regexp-extended separate sandbox
                                 unbuffered null-data
                                 (input *standard-input*)
                                 (stream *standard-output*))
  "Run sed from Lisp / REPL with options matching GNU sed.
When INPUT is a string or octet vector and FILES is NIL, transforms INPUT
via SED-STRING, optionally writes to STREAM, and returns the result.
When FILES are supplied, processes each file and writes to STREAM."
  (declare (ignore debug follow-symlinks in-place binary separate unbuffered))
  ;; Public REPL API accepts strings, lists, streams, and keywords.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((utf8 (utf8-locale-p))
         (sources (cond
                    (expressions
                     (if (listp expressions)
                         (mapcar (lambda (e) (if (consp e) e (cons :expr e)))
                                 expressions)
                         (list (cons :expr expressions))))
                    (t (list (cons :expr script-or-files)))))
         (prog (compile-script sources
                               :regexp-extended regexp-extended
                               :posix posix
                               :quiet quiet
                               :line-length line-length
                               :utf8 utf8
                               :sandbox sandbox
                               :null-data null-data))
         (file-list (cond
                      (files (if (listp files) files (list files)))
                      ((and expressions (not (null script-or-files)))
                       (if (listp script-or-files)
                           script-or-files
                           (list script-or-files)))
                      (t nil))))
    (cond
      ((and (null file-list) (or (stringp input) (typep input '(vector (unsigned-byte 8)))))
       (let ((res (sed-string prog input :utf8 utf8)))
         (when (and stream (stringp res))
           (write-string res stream))
         res))
      ((null file-list)
       (let* ((text (with-output-to-string (s)
                      (loop for line = (read-line input nil nil)
                            while line
                            do (write-string line s)
                               (write-char #\Newline s))))
              (res (sed-string prog text :utf8 utf8)))
         (when stream
           (write-string res stream))
         res))
      (t
       (dolist (path file-list t)
         (let* ((octets (with-open-file (in path :direction :input
                                                 :element-type '(unsigned-byte 8))
                          (let ((v (make-array (file-length in)
                                               :element-type '(unsigned-byte 8))))
                            (read-sequence v in)
                            v)))
                (res (sed-string prog octets :utf8 utf8)))
           (when stream
             (if (subtypep (stream-element-type stream) 'character)
                 (write-string
                  (sb-ext:octets-to-string res
                                           :external-format (if utf8
                                                                '(:utf-8 :replacement #\?)
                                                                :latin-1))
                  stream)
                 (write-sequence res stream)))))))))

;;; api.cl ends here

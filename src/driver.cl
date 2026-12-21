;;; driver.cl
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

;;; CLI execution driver for sed:
;;;   - Zero-copy mmap + parallel line-chunked processing for regular files.
;;;   - Check-only pre-pass and equal-length direct patch for -i in-place edits.
;;;   - Atomic temp-file write + backup suffix expansion for general -i edits.
;;;   - Streaming read(2) fallback for pipes / standard input.

;;; Code:

;; todo: when simplifying functions below, check if you can reuse code from
;; conslib so we don't repeat ourselves

(in-package :sed.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %resolve-in-place-target (path follow-symlinks)
  "Resolve symlink chain when FOLLOW-SYMLINKS is true; otherwise return PATH."
  (if (not follow-symlinks)
      path
      (let ((cur path))
        (dotimes (hop 40 cur)
          (declare (ignorable hop))
          (unless (with-file-status (st cur nil)
                    (= (logand (st-mode st) +s-ifmt+) +s-iflnk+))
            (return-from %resolve-in-place-target cur))
          (multiple-value-bind (target err) (readlink-string cur)
            (declare (ignore err))
            (unless target
              (return-from %resolve-in-place-target cur))
            (setf target (coerce (the string target) 'simple-string))
            (setf cur
                  (if (and (plusp (length target)) (char= (char target 0) #\/))
                      target
                      (let ((slash (position #\/ cur :from-end t)))
                        (if slash
                            (concatenate 'string (subseq cur 0 (1+ slash)) target)
                            target)))))))))

(defun %backup-name (path suffix)
  "Compute GNU sed -i backup filename from PATH and SUFFIX (expanding `*')."
  (declare (type string path)
           (type string suffix))
  (setf suffix (coerce suffix 'simple-string))
  (if (find #\* suffix)
      (with-output-to-string (out)
        (loop for ch across suffix
              do (if (char= ch #\*)
                     (write-string path out)
                     (write-char ch out))))
      (concatenate 'string path suffix)))

(defun %make-temp-path (target)
  "Create a unique sibling temp file for TARGET; returns (VALUES PATH FD ERRNO)."
  ;; Temp path formatting & syscalls.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with pid = (sb-posix:getpid)
        for attempt of-type fixnum from 0 below 100
        for candidate = (format nil "~a.sed~d.~d" target pid attempt)
        do (handler-case
               (let ((fd (sb-posix:open candidate
                                        (logior sb-posix:o-wronly
                                                sb-posix:o-creat
                                                sb-posix:o-excl)
                                        #o600)))
                 (return-from %make-temp-path (values candidate fd nil)))
             (sb-posix:syscall-error (e)
               (let ((errno (sb-posix:syscall-errno e)))
                 (unless (= errno sb-posix:eexist)
                   (return-from %make-temp-path (values nil -1 errno)))))))
  (values nil -1 sb-posix:eexist))

(defconstant +o-nofollow+ #+linux sb-posix:o-nofollow #-linux 0)
(defconstant +small-in-place-init+ (* 16 1024))
(defconstant +small-in-place-max+ (* 128 1024)
  "Files up to this size use a single read(2) into a per-worker buffer instead
of mmap/munmap in -i mode.")

(declaim (inline %st-nlink))
(defun %st-nlink (status)
  (declare (type sb-sys:system-area-pointer status))
  #+x86-64 (the fixnum (sb-sys:sap-ref-64 status 16))
  #-x86-64 (sb-sys:sap-ref-32 status 20))

(defun %read-exact-fd (fd buf size)
  "Read exactly SIZE bytes from FD into UB8-VECTOR BUF, retrying EINTR.
Returns T on full read, NIL on short read or error."
  (declare (type fixnum fd size)
           (type (simple-array (unsigned-byte 8) (*)) buf)
           (optimize (speed 3) (safety 0)))
  (sb-sys:with-pinned-objects (buf)
    (loop with sap = (sb-sys:vector-sap buf)
          with done of-type fixnum = 0
          while (< done size)
          do (let ((n (%read fd (sb-sys:sap+ sap done) (- size done))))
               (declare (type fixnum n))
               (cond ((> n 0) (incf done n))
                     ((= n 0) (return-from %read-exact-fd nil))
                     ((/= (errno) sb-posix:eintr)
                      (return-from %read-exact-fd nil))))
          finally (return t))))

(declaim (inline %open-fast))
(defun %open-fast (target flags eloop-only-p)
  "Open TARGET with FLAGS.  Return the descriptor and nil, or -1 and :FALLBACK
if the general way is to be tried, or -1 and :ERROR after a message.  That is
for a symbolic link, and, unless ELOOP-ONLY-P, for a file that may not be
opened as FLAGS ask."
  (let ((fd (%open target flags 0)))
    (declare (type fixnum fd))
    (if (>= fd 0)
        (values fd nil)
        (let ((err (errno)))
          (cond ((or (= err sb-posix:eloop)
                     (and (not eloop-only-p)
                          (or (= err sb-posix:eacces)
                              (= err sb-posix:erofs))))
                 (values -1 :fallback))
                (t
                 (diag-errno err "couldn't open file ~a" (quote-name target))
                 (values -1 :error)))))))


(declaim (inline %small-buffer))
(defun %small-buffer (small-state size)
  "A buffer for SIZE bytes: the one in SMALL-STATE, made larger if it has to
be, or a new one if there is no state."
  (declare (type fixnum size))
  (if small-state
      (let ((b (the (simple-array (unsigned-byte 8) (*)) (car small-state))))
        (if (>= (length b) size)
            b
            (setf (car small-state)
                  (make-array (max size (ash (length b) 1))
                              :element-type '(unsigned-byte 8)))))
      (make-array (max 1 size) :element-type '(unsigned-byte 8))))

(defun %write-patched (target sap size)
  "Write the SIZE bytes at SAP over the file TARGET.  Return :DONE, or
:FALLBACK if the file may not be opened for writing, or :ERROR after a
message."
  (declare (type fixnum size))
  (multiple-value-bind (wfd status)
      (%open-fast target (logior sb-posix:o-wronly +o-nofollow+) nil)
    (if status
        status
        (unwind-protect
             (let ((werr (full-write wfd sap size)))
               (cond (werr
                      (diag-errno werr "write error")
                      :error)
                     (t :done)))
          (%close wfd)))))

(defun %try-fast-in-place-small-fd (spec target fd size patch-p small-state)
  "Read SIZE bytes from already-open FD into a reusable buffer, check for
matches, and overwrite directly only on matching equal-length files."
  (declare (type fixnum fd size)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buf (%small-buffer small-state size)))
    (if (not (unwind-protect (%read-exact-fd fd buf size)
               (%close fd)))
        :fallback
        (let ((regs (if small-state
                        (cdr small-state)
                        (make-regexp-registers (sspec-regexp spec)))))
          (sb-sys:with-pinned-objects (buf)
            (let ((sap (sb-sys:vector-sap buf)))
              (cond ((not (sed-subst-check-chunk spec sap 0 size regs))
                     :done)
                    ((not patch-p)
                     :fallback)
                    (t
                     (sed-patch-in-place-chunk spec sap 0 size)
                     (%write-patched target sap size)))))))))

(defun %regular-file-size (fd)
  "The size of the file open as FD, if it is a regular file with one link, and
else nil."
  ;; The status is read through a SAP.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((st-buf (array sb-alien:unsigned-char 256)))
    (let ((st-sap (sb-alien:alien-sap st-buf)))
      (and (zerop (%fstat fd st-sap))
           (= (logand (st-mode st-sap) +s-ifmt+) +s-ifreg+)
           (= (%st-nlink st-sap) 1)
           (st-size st-sap)))))

(defun %patch-chunks (spec sap chunks run-workers)
  "Patch the CHUNKS of the mapped file at SAP in place, in RUN-WORKERS threads."
  (declare (type simple-vector chunks)
           (type fixnum run-workers)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((nchunks (length chunks)))
    (if (or (= nchunks 1) (= run-workers 1))
        (loop for i below nchunks
              for r = (svref chunks i)
              do (sed-patch-in-place-chunk spec sap (car r) (cdr r)))
        (run-parallel
         run-workers
         (lambda (tid actual buf-sap)
           (declare (ignore buf-sap))
           (loop for i of-type fixnum from tid below nchunks by actual
                 for r = (svref chunks i)
                 do (sed-patch-in-place-chunk spec sap (car r) (cdr r))))))))

(defun %any-chunk-hit-p (spec sap chunks run-workers small-state)
  "True if the substitution SPEC matches in some of the CHUNKS of the mapped
file at SAP, which RUN-WORKERS threads look through.  SMALL-STATE may hold
registers to use."
  (declare (type simple-vector chunks)
           (type fixnum run-workers)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((nchunks (length chunks)))
    (if (or (= nchunks 1) (= run-workers 1))
        (loop with regs = (if small-state
                              (cdr small-state)
                              (make-regexp-registers (sspec-regexp spec)))
              for i below nchunks
              for r = (svref chunks i)
              thereis (sed-subst-check-chunk spec sap (car r) (cdr r) regs))
        (let ((hit-flag (make-array 1 :element-type '(unsigned-byte 8)
                                      :initial-element 0)))
          (run-parallel
           run-workers
           (lambda (tid actual buf-sap)
             (declare (ignore buf-sap))
             (loop with regs = (make-regexp-registers (sspec-regexp spec))
                   for i of-type fixnum from tid below nchunks by actual
                   for r = (svref chunks i)
                   until (plusp (aref hit-flag 0))
                   when (sed-subst-check-chunk spec sap (car r) (cdr r) regs)
                     do (setf (aref hit-flag 0) 1)
                        (loop-finish))))
          (plusp (aref hit-flag 0))))))

(defun %map-in-place (program spec fd size threads patch-p small-state)
  "Map the file open as FD, of SIZE bytes, and patch it in place if PATCH-P,
else only look for matches.  Return :DONE, or :FALLBACK if the general way is
to be used.  The arguments are those of %TRY-FAST-IN-PLACE."
  (declare (type fixnum fd size threads)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sap (handler-case
                 (sb-posix:mmap (null-sap) size
                                (if patch-p
                                    (logior sb-posix:prot-read
                                            sb-posix:prot-write)
                                    sb-posix:prot-read)
                                (if patch-p
                                    sb-posix:map-shared
                                    sb-posix:map-private)
                                fd 0)
               (sb-posix:syscall-error () nil))))
    (if (null sap)
        :fallback
        (unwind-protect
             (let* ((workers (max 1 threads))
                    (chunks (compute-line-chunks
                             sap size workers (sed-program-line-delim program)))
                    (run-workers (min (length chunks) workers)))
               (cond (patch-p
                      (%patch-chunks spec sap chunks run-workers)
                      :done)
                     ((%any-chunk-hit-p spec sap chunks run-workers
                                        small-state)
                      :fallback)
                     (t :done)))
          (ignore-errors (sb-posix:munmap sap size))))))

(defun %fast-in-place-large (program spec target fd size threads patch-p
                             small-state)
  "The fast path of %TRY-FAST-IN-PLACE for a file open as FD that is more than
+SMALL-IN-PLACE-MAX+ bytes, and that is closed here."
  (declare (type fixnum fd size threads))
  (when patch-p
    (%close fd)
    (multiple-value-bind (wfd status)
        (%open-fast target (logior sb-posix:o-rdwr +o-nofollow+) nil)
      (when status
        (return-from %fast-in-place-large status))
      (setf fd wfd)))
  (unwind-protect
       (%map-in-place program spec fd size threads patch-p small-state)
    (%close fd)))

(defun %try-fast-in-place (program target threads &optional small-state)
  "Zero-lstat fast path for -i: O_NOFOLLOW open + stack %fstat; <=128 KiB
files use read(2), larger files use mmap check-only or direct equal-length
patch.  Return :DONE if the file is done, :ERROR after a message, and
:FALLBACK if the general way is to be used."
  (let ((spec (sed-program-fast-subst program)))
    (if (null spec)
        :fallback
        (multiple-value-bind (fd status)
            (%open-fast target (logior sb-posix:o-rdonly +o-nofollow+) t)
          (if status
              status
              (let ((size (%regular-file-size fd)))
                (cond ((null size)
                       (%close fd)
                       :fallback)
                      ((zerop size)
                       (%close fd)
                       :done)
                      (t
                       (let ((patch-p (sed-patch-in-place-p spec)))
                         ;; The descriptor goes to the function that is called.
                         (if (<= size +small-in-place-max+)
                             (%try-fast-in-place-small-fd
                              spec target fd size patch-p small-state)
                             (%fast-in-place-large
                              program spec target fd size threads patch-p
                              small-state)))))))))))

(defun %open-for-edit (target)
  "The descriptor of TARGET opened for reading, or nil after a message."
  (handler-case (sb-posix:open target sb-posix:o-rdonly)
    (sb-posix:syscall-error (e)
      (diag-errno (sb-posix:syscall-errno e)
                  "couldn't open file ~a" (quote-name target))
      nil)))

(defun %file-mode (fd)
  "The permission bits of the file open as FD, or those of a new file."
  (let ((mode #o644))
    (with-fd-status (st fd)
      (setf mode (logand (st-mode st) #o7777)))
    mode))

(defun %rename-or-complain (from to)
  "Rename the file FROM to TO.  Return true, or nil after a message."
  (handler-case (progn
                  (sb-posix:rename from to)
                  t)
    (sb-posix:syscall-error (e)
      (diag-errno (sb-posix:syscall-errno e)
                  "cannot rename ~a to ~a" (quote-name from) (quote-name to))
      nil)))

(defun %edit-through-temp-file (program in-fd target path suffix threads)
  "Run PROGRAM on the file TARGET, open as IN-FD, into a temporary file next to
it, which then takes the place of TARGET.  A backup is kept under SUFFIX if
it is not nil.  PATH is the name that the script sees.  Return the exit
status."
  ;; Syscalls and path manipulations.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((tmp-path nil)
        (tmp-fd -1)
        (renamed-p nil)
        (status 0))
    (unwind-protect
         (block edit
           (let ((mode (%file-mode in-fd)))
             (multiple-value-bind (tp tfd terr) (%make-temp-path target)
               (when terr
                 (diag-errno terr "couldn't open temporary file ~a"
                             (quote-name target))
                 (return-from edit +exit-fatal+))
               (setf tmp-path tp
                     tmp-fd tfd))
             (multiple-value-bind (rc kind err)
                 (process-fd-mmap-or-read program in-fd tmp-fd
                                          :threads threads
                                          :filename path)
               (when kind
                 (diag-errno err "~a" (if (eq kind :write)
                                          "write error"
                                          target))
                 (return-from edit +exit-fatal+))
               (setf status rc))
             (ignore-errors (sb-posix:fchmod tmp-fd mode))
             (ignore-errors (sb-posix:close tmp-fd))
             (setf tmp-fd -1)
             (when (and suffix
                        (not (%rename-or-complain
                              target (%backup-name target suffix))))
               (return-from edit +exit-fatal+))
             (unless (%rename-or-complain tmp-path target)
               (return-from edit +exit-fatal+))
             (setf renamed-p t)
             status))
      (ignore-errors (sb-posix:close in-fd))
      (when (>= tmp-fd 0)
        (ignore-errors (sb-posix:close tmp-fd)))
      (when (and tmp-path (not renamed-p))
        (ignore-errors (sb-posix:unlink tmp-path))))))

(defun %process-in-place-file (program path suffix follow-symlinks threads
                               &optional small-state)
  "Edit the file PATH in place, and keep a backup under SUFFIX if it is not
nil.  Return the exit status, 0 or 4."
  (let ((target (%resolve-in-place-target path follow-symlinks)))
    (when (null suffix)
      (case (%try-fast-in-place program target threads small-state)
        (:done (return-from %process-in-place-file 0))
        (:error (return-from %process-in-place-file +exit-fatal+))))
    (let ((in-fd (%open-for-edit target)))
      (if in-fd
          (%edit-through-temp-file program in-fd target path suffix threads)
          +exit-fatal+))))

(defun %finish-resumed-cycle (program state out-fd)
  "Run the cycle STATE kept for the next input, now that there is none."
  (sed.api::%execute-general-vm program (sb-sys:int-sap 0) 0 out-fd state t))

(defun %process-stream-file (program path out-fd threads
                             &key state (last-file-p t) unbuffered)
  "Process a single streaming file PATH (or \"-\" for stdin) to OUT-FD."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((stdin-p (string= path "-"))
         (in-fd (if stdin-p
                    0
                    (handler-case (sb-posix:open path sb-posix:o-rdonly)
                      (sb-posix:syscall-error (e)
                        (diag-errno (sb-posix:syscall-errno e)
                                    "can't read ~a" (quote-name path))
                        (return-from %process-stream-file +exit-bad-input+))))))
    (unwind-protect
         (multiple-value-bind (rc kind err)
             (process-fd-mmap-or-read program in-fd out-fd
                                      :threads threads
                                      :state state
                                      :last-file-p last-file-p
                                      :unbuffered unbuffered
                                      :filename path)
           (when kind
             (diag-errno err "~a" (if (eq kind :write) "write error" path)))
           rc)
      (unless stdin-p
        (ignore-errors (sb-posix:close in-fd))))))

(defun %decode-cli-scripts (scripts utf8)
  "Convert raw OS argv :expr bytes to UTF-8 strings when UTF8 locale is active."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (not utf8)
      scripts
      (loop for (kind . val) in scripts
            collect (cons kind
                          (if (and (eq kind :expr)
                                   (every (lambda (ch) (< (char-code ch) 256)) val))
                              (handler-case
                                  (sb-ext:octets-to-string (string-bytes val)
                                                           :external-format :utf-8)
                                (error () val))
                              val)))))

(defun %run-in-place-parallel (program files suffix follow threads)
  "Process multiple -i files in parallel, capped at 8 workers with lazy 16 KiB buffers."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((vec (coerce files 'simple-vector))
         (nfiles (length vec))
         (statuses (make-array nfiles :element-type 'fixnum :initial-element 0))
         (workers (min nfiles 8 (max 1 threads)))
         (per-file-threads (if (>= nfiles workers) 1 workers))
         (fast-spec (sed-program-fast-subst program)))
    (run-parallel
     workers
     (lambda (tid actual buf-sap)
       (declare (ignore buf-sap))
       (let ((small-state (when (and (null suffix) fast-spec)
                            (cons (make-array +small-in-place-init+
                                              :element-type '(unsigned-byte 8))
                                  (make-regexp-registers (sspec-regexp fast-spec))))))
         (loop for i of-type fixnum from tid below nfiles by actual
               do (setf (aref statuses i)
                        (%process-in-place-file program (svref vec i)
                                                suffix follow per-file-threads
                                                small-state))))))
    (let ((rc 0))
      (dotimes (i nfiles rc)
        (let ((s (aref statuses i)))
          (cond ((= s +exit-fatal+) (return-from %run-in-place-parallel +exit-fatal+))
                ((and (zerop rc) (not (zerop s))) (setf rc s))))))))

#+linux
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("memfd_create" %memfd-create) sb-alien:int
    (name sb-alien:c-string)
    (flags sb-alien:unsigned-int)))

(defun %open-staging-fd ()
  "Create an unlinked temporary/memory fd for ordered parallel -s output."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  #+linux
  (let ((fd (%memfd-create "sed-stage" 0)))
    (declare (type fixnum fd))
    (when (>= fd 0)
      (return-from %open-staging-fd fd)))
  (loop with pid = (sb-posix:getpid)
        for attempt of-type fixnum from 0 below 100
        for path = (format nil "/tmp/.sed-stage-~d-~d" pid attempt)
        do (handler-case
               (let ((fd (sb-posix:open path
                                        (logior sb-posix:o-rdwr
                                                sb-posix:o-creat
                                                sb-posix:o-excl)
                                        #o600)))
                 (ignore-errors (sb-posix:unlink path))
                 (return-from %open-staging-fd fd))
             (sb-posix:syscall-error () nil))
        finally (return -1)))

(defun %copy-staging-fd (src-fd out-fd)
  "Copy all written bytes from staged SRC-FD (via pread from offset 0) to OUT-FD.
Returns NIL on success or ERRNO."
  (declare (type fixnum src-fd out-fd)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buf (make-array (* 256 1024) :element-type '(unsigned-byte 8)))
        (off 0))
    (declare (type fixnum off))
    (sb-sys:with-pinned-objects (buf)
      (let ((sap (sb-sys:vector-sap buf)))
        (loop
          (let ((n (%pread src-fd sap (* 256 1024) off)))
            (declare (type fixnum n))
            (cond
              ((> n 0)
               (let ((werr (full-write out-fd sap n)))
                 (when werr (return-from %copy-staging-fd werr)))
               (incf off n))
              ((= n 0)
               (return-from %copy-staging-fd nil))
              ((/= (errno) sb-posix:eintr)
               (return-from %copy-staging-fd (errno))))))))))

(defun %run-separate-parallel (program files threads out-fd)
  "Process independent -s files in parallel; file 0 streams directly to OUT-FD,
files 1..N-1 stage into per-file memory/unlinked fds flushed in exact file order."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((vec (coerce files 'simple-vector))
         (nfiles (length vec))
         (workers (min nfiles 8 (max 1 threads)))
         (per-file-threads (if (>= nfiles workers)
                               1
                               (max 1 (floor threads workers))))
         (stage-fds (make-array nfiles :element-type 'fixnum :initial-element -1))
         (statuses (make-array nfiles :element-type 'fixnum :initial-element 0)))
    (unwind-protect
         (progn
           (loop for i of-type fixnum from 1 below nfiles
                 do (let ((fd (%open-staging-fd)))
                      (when (< fd 0)
                        ;; Fallback to serial execution if staging fd unavailable.
                        (return-from %run-separate-parallel :fallback))
                      (setf (aref stage-fds i) fd)))
           (run-parallel
            workers
            (lambda (tid actual buf-sap)
              (declare (ignore buf-sap))
              (loop for i of-type fixnum from tid below nfiles by actual
                    for dest-fd of-type fixnum = (if (zerop i) out-fd (aref stage-fds i))
                    do (setf (aref statuses i)
                             (%process-stream-file program (svref vec i) dest-fd
                                                   per-file-threads :last-file-p t)))))
           (let ((status 0))
             (dotimes (i nfiles status)
               (let ((s (aref statuses i)))
                 (when (= s +exit-fatal+)
                   (return-from %run-separate-parallel +exit-fatal+))
                 (unless (zerop s)
                   (setf status s)))
               (when (plusp i)
                 (let ((werr (%copy-staging-fd (aref stage-fds i) out-fd)))
                   (when werr
                     (diag-errno werr "write error")
                     (return-from %run-separate-parallel +exit-fatal+)))))))
      (loop for i of-type fixnum from 1 below nfiles
            for fd of-type fixnum = (aref stage-fds i)
            when (>= fd 0) do (ignore-errors (%close fd))))))

(declaim (ftype (function (t) (values (integer 1 #.most-positive-fixnum)
                                      &optional))
                %env-threads))
(defun %env-threads (unbuffered)
  "The number of threads to use: 1 if UNBUFFERED, else what SED_THREADS says,
or else the number of processors."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if unbuffered
      1
      (let ((raw (sb-ext:posix-getenv "SED_THREADS")))
        (if (and raw (plusp (length raw)))
            (let ((n (ignore-errors (parse-integer raw))))
              (if (and n (plusp n))
                  (min n most-positive-fixnum)
                  (ncpus)))
            (ncpus)))))

(defun %compile-cli-program (config utf8)
  "The program that the scripts of CONFIG make, for text that is UTF-8 if UTF8
is true.  If a script is wrong, return nil and the exit status, after a
message."
  (handler-case
      (compile-sed-program
       (%decode-cli-scripts (sed-config-scripts config) utf8)
       :dialect (if (sed-config-regexp-extended config) :ere :bre)
       :posix (sed-config-posix config)
       :quiet (sed-config-quiet config)
       :line-length (sed-config-line-length config)
       :utf8 utf8
       :sandbox (sed-config-sandbox config)
       :line-delim (if (sed-config-null-data config) 0 10))
    ((or invalid-regexp sed-script-error) (e)
      (diag "~a" e)
      (values nil (if (typep e 'sed-script-error)
                      (sed-script-error-status e)
                      +exit-bad-usage+)))))

(defun %run-in-place (program config threads)
  "Edit the files of CONFIG in place, with THREADS threads.  Return the exit
status."
  (declare (type fixnum threads))
  (let ((suffix (sed-config-in-place-suffix config))
        (follow (sed-config-follow-symlinks config))
        (files (sed-config-files config)))
    (if (and (> (length files) 1) (> threads 1))
        (%run-in-place-parallel program files suffix follow threads)
        (loop for path in files
              for rc of-type fixnum
                = (%process-in-place-file program path suffix follow threads)
              unless (zerop rc)
                do (return rc)
              finally (return 0)))))

(defun %separate-parallel-p (program files threads unbuffered)
  "True if the FILES may be run through PROGRAM one in each of THREADS threads,
as they are kept apart and none is standard input."
  (declare (type list files)
           (type fixnum threads))
  (let ((fkind (sed-program-fast-kind program)))
    (and (> (length files) 1)
         (> threads 1)
         (not unbuffered)
         (not (member "-" files :test #'equal))
         (sed-program-independent-p program)
         (or (null fkind) (>= (length files) threads)))))

(defun %run-stream-files (program config files state threads out-fd
                          unbuffered)
  "Run PROGRAM on each of FILES in turn, and return the exit status.  STATE
carries the cycle over from one file to the next, if it is not nil."
  (declare (type list files)
           (type fixnum threads))
  (unwind-protect
       (loop with status = 0
             for tail on files
             for path = (car tail)
             for last-p = (or (sed-config-separate config) (null (cdr tail)))
             for rc of-type fixnum
               = (%process-stream-file program path out-fd threads
                                       :state state
                                       :last-file-p last-p
                                       :unbuffered unbuffered)
             do (cond ((= rc +exit-fatal+)
                       (return rc))
                      ((not (zerop rc))
                       (setf status rc)))
                (when (and state (vm-quit-p state))
                  (return (vm-exit-code state)))
             finally (return status))
    (when (and state (vm-resume-pc state))
      ;; The inputs after the last cycle gave no line to finish it.
      (%finish-resumed-cycle program state out-fd))
    (close-vm-state-files state)))

(defun %run-streams (program config threads out-fd)
  "Run PROGRAM on the files of CONFIG, or on standard input if it has none."
  (declare (type fixnum threads))
  (let* ((files (or (sed-config-files config) (list "-")))
         (unbuffered (sed-config-unbuffered config))
         (fkind (sed-program-fast-kind program))
         (continuous-p (and (not (sed-config-separate config))
                            (not (member fkind '(:subst :filter :translit)))
                            (> (length files) 1)))
         (state (when continuous-p (make-sed-vm-state)))
         (parallel (when (and (sed-config-separate config)
                              (%separate-parallel-p program files threads
                                                    unbuffered))
                     (%run-separate-parallel program files threads out-fd))))
    (if (and parallel (not (eq parallel :fallback)))
        parallel
        (%run-stream-files program config files state threads out-fd
                           unbuffered))))

(defun run (config &key (out-fd 1))
  "Execute sed according to CONFIG; returns the exit status."
  (when (and (sed-config-in-place config) (null (sed-config-files config)))
    (diag "no input files")
    (return-from run +exit-fatal+))
  (let ((utf8 (utf8-locale-p)))
    (multiple-value-bind (program status) (%compile-cli-program config utf8)
      (if (null program)
          status
          (let ((threads (%env-threads (sed-config-unbuffered config))))
            (when (sed-config-debug config)
              (debug-start program out-fd))
            (if (sed-config-in-place config)
                (%run-in-place program config threads)
                (%run-streams program config threads out-fd)))))))

;;; driver.cl ends here

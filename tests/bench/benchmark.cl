;;; benchmark.cl
;;; Copyright (C) 2026  Arthur Miller
;;;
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
;;;
;;; In-process REPL benchmarks for cons-sed using trivial-benchmark (no SBCL
;;; startup overhead).  Compares runtime cons-re SIMD tiers (:scalar, :swar,
;;; :avx2, :avx512) without recompiling.
;;;
;;; Usage from REPL:
;;;   (asdf:load-system "cons-sed")
;;;   (asdf:load-system "trivial-benchmark")
;;;   (load "tests/bench/benchmark.cl")
;;;   (sed-benchmark:sed-suite :iterations 10)
;;;   (sed-benchmark:sed-suite :only "range" :tiers '(:scalar :swar :avx512) :report t)
;;;   (sed-benchmark:sed-simple "tests/bench/data/lines-16m-dense.txt"
;;;                             "s/[a-z]+/Z/g" :regexp-extended t :iterations 20)

;;; Code:

(defpackage #:sed-benchmark
  (:use #:cl)
  (:export #:*data-dir*
           #:*cases*
           #:sed-simple
           #:sed-suite))

(in-package #:sed-benchmark)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (org.shirakumo.trivial-benchmark:add-nickname))

(defvar *here*
  (let ((file (or *load-truename* *compile-file-truename*)))
    (if file
        (make-pathname :name nil :type nil :defaults file)
        *default-pathname-defaults*)))

(defvar *data-dir* (merge-pathnames "data/" *here*))

;; (label file script &key regexp-extended quiet utf8)
(defparameter *cases*
  '(("s/a/X/g          16M sparse" "lines-16m-sparse.txt" "s/a/X/g")
    ("s/a/X/g          16M dense"  "lines-16m-dense.txt"  "s/a/X/g")
    ("s/a/X/gI         16M dense"  "lines-16m-dense.txt"  "s/a/X/gI")
    ("s/foobar/QUX/g   16M sparse" "lines-16m-sparse.txt" "s/foobar/QUX/g")
    ("s/foobar/QUX/g   16M dense"  "lines-16m-dense.txt"  "s/foobar/QUX/g")
    ("-E s/alt/HIT/g   16M sparse" "lines-16m-sparse.txt" "s/foo|bar|baz/HIT/g" :regexp-extended t)
    ("-E s/[a-z]+/Z/g  16M dense"  "lines-16m-dense.txt"  "s/[a-z]+/Z/g"        :regexp-extended t)
    ("-E s/[a-zA-Z]+/Z 16M dense"  "lines-16m-dense.txt"  "s/[a-zA-Z]+/Z/g"     :regexp-extended t)
    ("-E s/[^f]+/Z/g   16M dense"  "lines-16m-dense.txt"  "s/[^f]+/Z/g"         :regexp-extended t)
    ("-E s/\\s+/ /g     16M dense" "lines-16m-dense.txt"  "s/\\s+/ /g"          :regexp-extended t :utf8 t)
    ("-E s/\\w+/W/g     16M dense" "lines-16m-dense.txt"  "s/\\w+/W/g"          :regexp-extended t :utf8 t)
    ("-E s/foobar$/E   16M sparse" "lines-16m-sparse.txt" "s/foobar$/E/"        :regexp-extended t)
    ("-E s/.*/\\U&/    16M dense"  "lines-16m-dense.txt"  "s/.*/\\U&/"          :regexp-extended t)
    ("y/a-z/A-Z/       16M dense"  "lines-16m-dense.txt"  "y/abcdefghijklmnopqrstuvwxyz/ABCDEFGHIJKLMNOPQRSTUVWXYZ/")
    ("-n /foobar/p     16M sparse" "lines-16m-sparse.txt" "/foobar/p"           :quiet t)
    ("-n 1~2p          16M sparse" "lines-16m-sparse.txt" "1~2p"                :quiet t)))

(defun %file-byte-size (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (file-length s)))

(defun %median (numbers)
  (let* ((sorted (sort (copy-list numbers) #'<))
         (n (length sorted))
         (mid (floor n 2)))
    (if (oddp n)
        (nth mid sorted)
        (* 0.5d0 (+ (nth (1- mid) sorted) (nth mid sorted))))))

(defun %geomean (ratios)
  (exp (/ (reduce #'+ (mapcar (lambda (x) (log (max 1d-9 (float x 1d0)))) ratios))
          (max 1 (length ratios)))))

(defun %default-tiers ()
  (let ((compiled (cons-re:compiled-tiers)))
    (loop for tier in '(:scalar :swar :avx2 :avx512)
          when (member tier compiled)
            collect tier)))

(defun %sed-file-once (program path devnull-fd threads)
  (let ((in-fd (sb-posix:open path sb-posix:o-rdonly)))
    (unwind-protect
         (multiple-value-bind (rc kind err)
             (if threads
                 (sed.api:process-fd-mmap-or-read program in-fd devnull-fd
                                                  :threads threads)
                 (sed.api:process-fd-mmap-or-read program in-fd devnull-fd))
           (declare (ignore kind))
           (unless (zerop rc)
             (error "process-fd-mmap-or-read failed on ~a: rc=~d errno=~a"
                    path rc err)))
      (sb-posix:close in-fd))))

(defun %sample-program (program path devnull-fd tier
                        &key (iterations 10) (warmup 2) threads)
  "Benchmark PROGRAM on PATH writing to DEVNULL-FD with CONS-RE:*SIMD-TIER* = TIER.
Returns (VALUES TIMER MEDIAN-SEC BEST-SEC CONSED-PER-ITER)."
  (declare (optimize (speed 1) (safety 1) (debug 2)))
  (let ((cons-re:*simd-tier* tier)
        (timer (make-instance 'tb:timer))
        (times '())
        (consed 0)
        (inv-tps (/ 1d0 (float internal-time-units-per-second 1d0))))
    (loop repeat warmup do (%sed-file-once program path devnull-fd threads))
    (loop repeat iterations do
      (tb:with-sampling (timer)
        (let ((c0 (sb-ext:get-bytes-consed))
              (t0 (get-internal-real-time)))
          (%sed-file-once program path devnull-fd threads)
          (let ((dt (max 1 (- (get-internal-real-time) t0)))
                (dc (- (sb-ext:get-bytes-consed) c0)))
            (incf consed dc)
            (push (* dt inv-tps) times)))))
    (values timer
            (%median times)
            (reduce #'min times)
            (round consed iterations))))

(defun sed-simple (file-path script &key regexp-extended quiet (utf8 nil)
                                         (iterations 10) (warmup 2)
                                         (tier (cons-re:detect-simd-tier))
                                         threads (report t))
  "Benchmark sed SCRIPT on FILE-PATH in-process using runtime TIER."
  (declare (optimize (speed 1) (safety 1) (debug 2)))
  (let* ((path (namestring (truename file-path)))
         (bytes (%file-byte-size path))
         (program (sed.api:compile-script script
                                          :regexp-extended regexp-extended
                                          :quiet quiet
                                          :utf8 utf8))
         (devnull (sb-posix:open "/dev/null" sb-posix:o-wronly)))
    (unwind-protect
         (multiple-value-bind (timer med best consed)
             (%sample-program program path devnull tier
                              :iterations iterations :warmup warmup
                              :threads threads)
           (format t "~%=== sed ~s on '~a' (~,2f MB, tier=~a, threads=~a, ~d iters) ===~%"
                   script path (/ bytes 1d6) tier (or threads :auto) iterations)
           (format t "median: ~,2f ms (~,1f MB/s) | best: ~,2f ms (~,1f MB/s) | consed/iter: ~:d B~%"
                   (* med 1d3) (/ bytes 1d6 med)
                   (* best 1d3) (/ bytes 1d6 best)
                   consed)
           (when report
             (tb:report timer))
           (values timer med best consed))
      (sb-posix:close devnull))))

(defun sed-suite (&key (iterations 10) (warmup 2) (only "")
                       (tiers (%default-tiers)) threads
                       (report nil) (data-dir *data-dir*))
  "Benchmark all cases in *CASES* (filtered by substring ONLY) in-process.
Compares every tier in TIERS (default: all compiled tiers) using median MB/s."
  (declare (optimize (speed 1) (safety 1) (debug 2)))
  (let ((devnull (sb-posix:open "/dev/null" sb-posix:o-wronly))
        (rows '())
        (tier-list (remove-if-not (lambda (tr) (member tr (cons-re:compiled-tiers)))
                                  tiers)))
    (when (null tier-list)
      (error "No compiled tiers in ~s" tiers))
    (unwind-protect
         (loop for (name file script . keys) in *cases*
               when (search only name)
                 do (let* ((path (namestring (truename (merge-pathnames file data-dir))))
                           (bytes (%file-byte-size path))
                           (utf8 (getf keys :utf8))
                           (program (sed.api:compile-script
                                     script
                                     :regexp-extended (getf keys :regexp-extended)
                                     :quiet (getf keys :quiet)
                                     :utf8 utf8))
                           (results '()))
                      (dolist (tier tier-list)
                        (multiple-value-bind (timer med best consed)
                            (%sample-program program path devnull tier
                                             :iterations iterations :warmup warmup
                                             :threads threads)
                          (when report
                            (format t "~%--- ~a (tier=~a) ---~%" name tier)
                            (tb:report timer))
                          (push (list tier (/ bytes 1d6 med) (/ bytes 1d6 best) consed)
                                results)))
                      (push (cons name (nreverse results)) rows)))
      (sb-posix:close devnull))
    (setf rows (nreverse rows))
    (format t "~%sed REPL benchmark (trivial-benchmark, threads=~a, ~d iters, ~d warmup; MB/s = 10^6 B/s)~%"
            (or threads :auto) iterations warmup)
    (format t "~28a" "case")
    (dolist (tier tier-list)
      (format t " ~9a" (string-downcase (symbol-name tier))))
    (when (and (member :scalar tier-list) (member :swar tier-list))
      (format t " ~9a" "swar/sc"))
    (let ((top (first (last tier-list))))
      (when (and (member :swar tier-list) (not (eq top :swar)))
        (format t " ~9a" (format nil "~a/swar" (string-downcase (symbol-name top))))))
    (terpri)
    (let ((r-swar-sc '())
          (r-top-swar '())
          (top (first (last tier-list))))
      (dolist (row rows)
        (destructuring-bind (name . results) row
          (format t "~28a" name)
          (dolist (entry results)
            (format t " ~9,1f" (second entry)))
          (let ((sc (second (assoc :scalar results)))
                (sw (second (assoc :swar results)))
                (tp (second (assoc top results))))
            (when (and sc sw)
              (let ((ratio (/ sw (max 1d-9 sc))))
                (push ratio r-swar-sc)
                (format t " ~8,2fx" ratio)))
            (when (and sw tp (not (eq top :swar)))
              (let ((ratio (/ tp (max 1d-9 sw))))
                (push ratio r-top-swar)
                (format t " ~8,2fx" ratio))))
          (terpri)))
      (when (and rows (or r-swar-sc r-top-swar))
        (format t "~%~28a" (format nil "geomean (~d cases)" (length rows)))
        (dolist (tier tier-list)
          (declare (ignore tier))
          (format t " ~9a" ""))
        (when r-swar-sc
          (format t " ~8,2fx" (%geomean r-swar-sc)))
        (when r-top-swar
          (format t " ~8,2fx" (%geomean r-top-swar)))
        (terpri)))
    (values)))

;;; benchmark.cl ends here

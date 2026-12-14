;;; make-data.cl -- Deterministic corpus generator for sed 3x3 benchmarks.
;;; Usage: run-sbcl.sh --noinform --no-userinit --non-interactive --load make-data.cl -- DATA-DIR

(require :asdf)
(load (merge-pathnames "../../../consutils/tests/common/gnu-test.cl" *load-truename*))
(asdf:load-asd (merge-pathnames "../../sed.asd" *load-truename*))
(asdf:load-system :sed/api :verbose nil)

(defpackage #:consutils.bench.sed-data
  (:use #:cl #:consutils.gnu-test))

(in-package #:consutils.bench.sed-data)

(defun make-synthetic-lines (target-bytes line-width seed &key (delim 10) tags (tag-every 0))
  "Build ~TARGET-BYTES of deterministic lowercase ASCII lines of LINE-WIDTH."
  (let* ((rng (make-rng seed))
         (buf (make-array target-bytes :element-type '(unsigned-byte 8)))
         (pos 0)
         (line-no 0)
         (ntags (length tags)))
    (loop while (< pos target-bytes)
          do (let* ((rem (- target-bytes pos))
                    (len (min line-width (1- rem))))
               (dotimes (i len)
                 (setf (aref buf (+ pos i)) (+ 97 (rng-int rng 26))))
               (when (and (plusp ntags) (plusp tag-every) (zerop (mod line-no tag-every)))
                 (let ((tag (svref tags (mod (floor line-no tag-every) ntags))))
                   (when (>= len (length tag))
                     (replace buf tag :start1 (+ pos (floor (- len (length tag)) 2))))))
               (incf pos len)
               (when (< pos target-bytes)
                 (setf (aref buf pos) delim)
                 (incf pos))
               (incf line-no)))
    buf))

(let ((data-dir (first (cli-positional-args)))
      (tags (vector (latin1->bytes "foobar")
                    (latin1->bytes "bar")
                    (latin1->bytes "baz"))))
  (unless data-dir
    (format *error-output* "Usage: make-data.cl DATA-DIR~%")
    (sb-ext:exit :code 1))
  (write-bytes-file (path-join data-dir "lines-16m-sparse.txt")
                    (make-synthetic-lines (ash 16 20) 80 42 :tags tags :tag-every 200))
  (write-bytes-file (path-join data-dir "lines-16m-dense.txt")
                    (make-synthetic-lines (ash 16 20) 80 43 :tags tags :tag-every 2))
  (write-bytes-file (path-join data-dir "lines-128m-sparse.txt")
                    (make-synthetic-lines (ash 128 20) 80 44 :tags tags :tag-every 200))
  (write-bytes-file (path-join data-dir "lines-128m-dense.txt")
                    (make-synthetic-lines (ash 128 20) 80 45 :tags tags :tag-every 2))
  (format t "Generated sed 3x3 benchmark corpora in ~a~%" data-dir))

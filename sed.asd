(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (require :sb-simd)
  (unless (find-package :sed.system)
    (defpackage :sed.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up "common"))
                      dir))
             (char-classes (probe-file
                            (merge-pathnames
                             (make-pathname
                              :directory '(:relative :up :up "character-classes"))
                             dir))))
        (when char-classes
          (pushnew char-classes asdf:*central-registry* :test #'equal))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :sed.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :sed/api
  :description "sed program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix"
               "sb-simd"
               "character-classes"
               "consutils-common"
               "consutils-io"
               "consutils-pool")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "common")
                             (src "regex")
                             (src "regex-parse")
                             (src "regex-compile")
                             (src "regex-prefilter")
                             (src "regex-disasm")
                             (src "regex-simd")
                             (src "regex-jit")
                             (src "regex-vm")
                             (src "subst")
                             (src "script")
                             (src "api")))))

(defsystem :sed
  :description "sed program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:sed/api "sb-posix" "consutils-common" "consutils-io")
  :build-operation program-op
  :build-pathname "../bin/sed"
  :entry-point "sed::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "driver")
                             (src "main")))))

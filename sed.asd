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
                      (make-pathname :directory '(:relative :up "conslib"))
                      dir))
             (char-classes (probe-file
                            (merge-pathnames
                             (make-pathname
                              :directory '(:relative :up "character-classes"))
                             dir)))
             (cons-rg (probe-file
                       (merge-pathnames
                        (make-pathname :directory '(:relative :up "cons-rg"))
                        dir))))
        (when char-classes
          (pushnew char-classes asdf:*central-registry* :test #'equal))
        (when cons-rg
          (pushnew cons-rg asdf:*central-registry* :test #'equal))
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
               "conslib-common" "conslib-spawn"
               "conslib-io"
               "conslib-pool"
               "cons-rg")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "common")
                             (src "subst")
                             (src "script")
                             (src "debug")
                             (src "api")))))

(defsystem :sed/repl
  :description "sed program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:sed/api "sb-posix" "conslib-common" "conslib-io")
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "options")
                             (src "driver")
                             (src "repl")))))

(defsystem :sed
  :description "sed program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:sed/repl "sb-posix" "conslib-common" "conslib-cli"
               "conslib-io")
  :build-operation program-op
  :build-pathname "bin/sed"
  :entry-point "sed::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "main")))))

;;; packages.cl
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

(in-package #:cl-user)

(defpackage #:sed.cli
  (:nicknames #:sed)
  (:use #:cl #:sed.api)
  (:import-from #:conslib.common
   #:+s-ifmt+
   #:+s-iflnk+
   #:+s-ifreg+
   #:*package-help-header*
   #:%close
   #:%fstat
   #:with-fd-status
   #:with-file-status
   #:define-main
   #:diag
   #:diag-errno
   #:errno
   #:%open
   #:quote-name
   #:%pread
   #:%read
   #:readlink-string
   #:st-mode
   #:st-size
   #:strerror
   #:string-bytes
   #:usage-failure
   #:utf8-locale-p
   #:with-cli-args
   #:print-version-info
   #:with-help-and-version
   #:*program-name*
   #:*signal-usage-errors*)
  (:import-from #:conslib.io
   #:call-with-output-fd
   #:full-write
   #:full-writev
   #:null-sap)
  (:import-from #:conslib.pool
   #:ncpus
   #:run-parallel)
  (:export
   ;; Re-exported from sed.api
   #:+exit-bad-usage+
   #:+exit-bad-input+
   #:+exit-fatal+
   #:sed-config
   #:make-sed-config
   #:sed-config-action
   #:sed-config-quiet
   #:sed-config-debug
   #:sed-config-scripts
   #:sed-config-follow-symlinks
   #:sed-config-in-place
   #:sed-config-in-place-suffix
   #:sed-config-line-length
   #:sed-config-posix
   #:sed-config-binary
   #:sed-config-regexp-extended
   #:sed-config-separate
   #:sed-config-sandbox
   #:sed-config-unbuffered
   #:sed-config-null-data
   #:sed-config-files
   #:compile-script
   #:sed-string
   #:sed

   ;; CLI
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here

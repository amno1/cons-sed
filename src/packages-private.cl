;;; packages-private.cl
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

#-sbcl
(error "This program requires SBCL.")

(in-package #:cl-user)

(defpackage #:sed.api
  (:use #:cl #:cons-re)
  (:import-from #:conslib.common
   #:cstr
   #:cstring
   #:diag
   #:diag-errno
   #:errno
   #:fpopcount
   #:ftzcnt
   #:quote-name
   #:read-all-fd
   #:spawn-process
   #:st-mode
   #:st-size
   #:with-fd-status
   #:+s-ifmt+
   #:+s-ifreg+
   #:strerror
   #:string-bytes
   #:to-octets
   #:utf8-locale-p
   #:wait-process
   #:%close
   #:%pipe2
   #:%posix-fadvise
   #:%read
   #:%write
   #:+exit-failure+
   #:+exit-success+
   #:+spawn-reset-signals+)
  (:import-from #:conslib.io
   #:+io-buffer-size+
   #:+posix-fadv-sequential+
   #:+madv-willneed+
   #:+madv-dontneed+
   #:+madv-hugepage+
   #:%madvise
   #:copy-fd-range
   #:full-pread
   #:full-pread-ub8
   #:full-write
   #:full-writev
   #:null-sap
   #:stream-fd-lines)
  (:import-from #:conslib.pool
   #:checkout-workers
   #:dispatch-worker
   #:lease-worker-count
   #:ncpus
   #:release-workers
   #:run-parallel
   #:wait-lease)
  (:import-from #:character-classes
   #:alphabetic-char-p
   #:alphanumeric-char-p
   #:ascii-char-p
   #:blank-char-p
   #:control-char-p
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:lowercase-char-p
   #:printing-char-p
   #:punctuation-char-p
   #:uppercase-char-p
   #:visible-char-p
   #:whitespace-char-p
   #:word-char-p)
  (:local-nicknames
   #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
   (#:avx2 #:sb-simd-avx2)
   #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
   (#:avx512bw #:sb-simd-avx512bw))
  (:export
   ;; Globals and exit codes
   #:*invocation-name*
   #:+exit-bad-usage+
   #:+exit-bad-input+
   #:+exit-fatal+

   ;; Configuration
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

   ;; Substitution & slab engine
   #:out-slab
   #:make-out-slab
   #:slab-buf
   #:slab-len
   #:slab-ensure
   #:slab-append-sap
   #:slab-append-u8
   #:subst-spec
   #:make-subst-spec
   #:sspec-regexp
   #:sed-subst-chunk
   #:sed-subst-check-chunk
   #:sed-patch-in-place-p
   #:sed-patch-in-place-chunk
   #:compute-line-chunks
   #:sed-subst-slice-parallel
   #:sed-subst-sap-parallel
   #:sed-subst-sap-to-slab
   #:sed-filter-chunk
   #:sed-filter-sap-parallel
   #:sed-translit-chunk
   #:sed-translit-sap-parallel
   #:sed-head-sap
   #:sed-tail-sap
   #:sed-trim-lines-sap
   #:sed-range-subst-sap
   #:sed-filter-write-sap
   #:sed-subst-write-sap
   #:sed-regex-range-subst-sap
   #:sed-regex-range-filter-sap

   ;; Script compiler & execution
   #:sed-script-error
   #:sed-script-error-message
   #:sed-script-error-location
   #:sed-script-error-status
   #:sed-program
   #:sed-program-fast-subst
   #:sed-program-fast-kind
   #:sed-program-line-delim
   #:sed-program-independent-p
   #:sed-vm-state
   #:make-sed-vm-state
   #:close-vm-state-files
   #:vm-line-no
   #:vm-quit-p
   #:vm-resume-pc
   #:vm-exit-code
   #:compile-sed-program
   #:interpret-program
   #:debug-start
   #:dispatch-program
   #:process-fd-mmap-or-read

   ;; Programmatic / REPL API
   #:compile-script
   #:sed-string))

;;;

;;; The package SED.DRIVER is private: the code behind the command
;;; and the REPL entry point.  Nothing is exported from it.

(defpackage #:sed.driver
  (:use #:cl #:sed.api)
  (:import-from #:cons-re
   #:invalid-regexp
   #:make-regexp-registers)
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
   #:full-pread-ub8
   #:full-write
   #:full-writev
   #:null-sap)
  (:import-from #:conslib.pool
   #:ncpus
   #:run-parallel))

;;; packages-private.cl ends here

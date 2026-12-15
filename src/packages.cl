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

;;; The package SED holds what a Lisp program needs, nothing else.
(defpackage #:sed
  (:use)
  (:import-from #:sed.api
   #:sed-string
   #:sed-script-error
   #:sed-script-error-message
   #:sed-script-error-location)
  (:import-from #:conslib.common #:usage-error)
  (:export
   #:sed
   #:sed-string
   #:sed-script-error
   #:sed-script-error-message
   #:sed-script-error-location
   #:usage-error))

;;; packages.cl ends here

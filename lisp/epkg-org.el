;;; epkg-org.el --- Various Org mode utilities  -*- lexical-binding:t -*-

;; Copyright (C) 2016-2027 Jonas Bernoulli

;; Author: Jonas Bernoulli <emacs.epkg@jonas.bernoulli.dev>
;; Homepage: https://github.com/emacscollective/epkg
;; Keywords: tools

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published
;; by the Free Software Foundation, either version 3 of the License,
;; or (at your option) any later version.
;;
;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Epkg itself does not use the utilities defined here.  They are
;; only intended for third-party packages and the Emir tools used
;; to generate reports about the information in the Epkg database.

;;; Code:

(require 'epkg)

(defun epkg-add-org-header (rows header &optional nocount)
  "Prepend HEADER to ROWS if the latter is non-nil.
Usage:

#+name: addheader
#+header: :var header=\"\" :var rows=\"\"
#+begin_src elisp :hlines yes :results none
  (require \\='epkg-org)
  (epkg-add-org-header rows header)
#+end_src

#+begin_src emacs-lisp :post addheader(\\='(\"Column 1\" ...),*this*)
  (epkg-sql [:select ...])
#+end_src"
  (cond
    ((equal rows "") nil)
    (rows
     (let ((sort nil)
           (prev nil)
           (n 0))
       (when (numberp (car header))
         (setq sort (partial #'nth (car header)))
         (setq header (cdr header)))
       (dolist (row rows)
         (unless (eq row 'hline)
           (unless (equal (car row) prev)
             (incf n))
           (setq prev (car row))))
       (append (if nocount
                   (list header)
                 (list (cons (format "%s (%s)" (car header) n)
                             (cdr header))))
               (list 'hline)
               (mapcar (lambda (row)
                         (if (eq row 'hline)
                             'hline
                           (mapcar (##or % "") row)))
                       (if sort
                           (compat-call sort rows :lessp #'string< :key sort)
                         rows)))))))

(defun epkg-org-link (name)
  (let ((pkg (epkg name)))
    (cond-let
      ([repopage (oref pkg repopage)]
       (if-let ((user (oref pkg upstream-user))
                (name (oref pkg upstream-name)))
           (format "[[%s][%s/%s]]" repopage user name)
         (format "[[%s]]" repopage)))
      ([homepage (oref pkg homepage)]
       (cl-typecase pkg
         (epkg-gnu-package    (format "[[%s][gnu:%s]]" homepage name))
         (epkg-nongnu-package (format "[[%s][nongnu:%s]]" homepage name))
         (t                   (format "[[%s]]" homepage)))))))

(defun melpa-org-link (name)
  (let ((rcp (epkg-get-recipe 'melpa name)))
    (if-let ((repopage (oref rcp repopage)))
        (format "[[%s][%s]]" repopage (oref rcp repo))
      (oref rcp url))))

(defmacro epkg--sql-keep (form sql &rest args)
  `(seq-keep (lambda (row)
               (cl-destructuring-bind
                   ,(append (aref sql (1+ (or (seq-position sql :distinct)
                                              (seq-position sql :select))))
                            nil)
                   row
                 ,form))
             (epkg-sql ,sql ,@args)))

;;; _
(provide 'epkg-org)
;; Local Variables:
;; read-symbol-shorthands: (
;;   ("and$"       . "cond-let--and$")
;;   ("thread$"    . "cond-let--thread$")
;;   ("when$"      . "cond-let--when$")
;;   ("and-let*"   . "cond-let--and-let*")
;;   ("and-let"    . "cond-let--and-let")
;;   ("if-let*"    . "cond-let--if-let*")
;;   ("if-let"     . "cond-let--if-let")
;;   ("when-let*"  . "cond-let--when-let*")
;;   ("when-let"   . "cond-let--when-let")
;;   ("while-let*" . "cond-let--while-let*")
;;   ("while-let"  . "cond-let--while-let")
;;   ("partial"    . "llama--left-apply-partially")
;;   ("rpartial"   . "llama--right-apply-partially"))
;; End:
;;; epkg-org.el ends here

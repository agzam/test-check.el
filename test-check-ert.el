;;; test-check-ert.el --- ERT integration for test-check -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Homepage: https://github.com/agzam/test-check.el
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;; Code:

(require 'ert)
(require 'seq)
(require 'test-check)

(defcustom test-check-ert-default-test-count 100
  "Number of trials of a `test-check-defspec' that names no count."
  :type 'natnum
  :group 'test-check)

(defun test-check-ert--run (options property times quick-check-args)
  "Run PROPERTY with `test-check-quick-check' for a `test-check-defspec'.
OPTIONS is the spec's count or plist.  TIMES and QUICK-CHECK-ARGS, the
arguments of the spec's function, override it."
  (let ((opts (if (integerp options) (list :num-tests options) options)))
    (apply #'test-check-quick-check
           (or times (plist-get opts :num-tests) test-check-ert-default-test-count)
           property
           (append quick-check-args
                   (seq-mapcat (lambda (key)
                                 (and (plist-member opts key) (list key (plist-get opts key))))
                               '(:seed :max-size :reporter-fn))))))

(defun test-check-ert--check (result)
  "Fail the running ERT test unless RESULT of `test-check-quick-check' passed."
  (unless (plist-get result :pass?)
    (let ((shrunk (plist-get result :shrunk)))
      (ert-fail (list :smallest (plist-get shrunk :smallest)
                      :result (plist-get shrunk :result)
                      :seed (plist-get result :seed)
                      :fail (plist-get result :fail)
                      :num-tests (plist-get result :num-tests))))))

(defmacro test-check-defspec (name &rest args)
  "Define NAME as an ERT test and a function that check a property.
ARGS is [OPTIONS] PROPERTY: OPTIONS is a trial count or a plist of :num-tests,
:seed, :max-size and :reporter-fn.  (NAME [TIMES &rest QUICK-CHECK-ARGS])
runs PROPERTY and returns the `test-check-quick-check' result."
  (declare (indent 1))
  (pcase-let* ((`(,options ,property)
                (pcase args
                  (`(,property) (list nil property))
                  (`(,options ,property) (list options property))
                  (_ (error "Expected (test-check-defspec NAME [OPTIONS] PROPERTY)"))))
               (options (if (and (consp options) (keywordp (car options)))
                            (list 'quote options)
                          options)))
    `(progn
       (defun ,name (&optional times &rest quick-check-args)
         ,(format "Check the property of the spec `%s'.\n%s" name
                  "TIMES and QUICK-CHECK-ARGS override the options of the spec.")
         (test-check-ert--run ,options ,property times quick-check-args))
       (ert-deftest ,name ()
         ,(format "Check the property of `%s' with `test-check-quick-check'." name)
         (test-check-ert--check (test-check-ert--run ,options ,property nil nil))))))

(provide 'test-check-ert)
;;; test-check-ert.el ends here

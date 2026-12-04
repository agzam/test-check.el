;;; test-check-prop.el --- Properties for test-check -*- lexical-binding: t; -*-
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

(require 'test-check-gen)

(defun test-check-prop--outcome (function args)
  "Return the outcome plist of FUNCTION applied to the vector ARGS.
An error counts as a failure whose result is the condition."
  (condition-case err
      (let ((result (apply function (append args nil))))
        (list :pass? (and result t) :result result :args args))
    (error (list :pass? nil :result err :args args))))

(defun test-check-prop-for-all* (generators function)
  "Return the property that FUNCTION is non-nil for all values of GENERATORS.
GENERATORS is a list; FUNCTION takes one argument per generator."
  (test-check-gen-fmap (lambda (args) (test-check-prop--outcome function args))
                       (apply #'test-check-gen-tuple generators)))

(eval-and-compile
  (defun test-check-prop--bind (pairs args body)
    "Return BODY wrapped so each pattern in PAIRS binds its symbol in ARGS."
    (if (null pairs)
        `(progn ,@body)
      (test-check-gen--destructure
       (caar pairs) (car args)
       (list (test-check-prop--bind (cdr pairs) (cdr args) body))))))

(defmacro test-check-prop-for-all (bindings &rest body)
  "Return the property that BODY is non-nil for all values from BINDINGS.
BINDINGS is a vector [PATTERN GENERATOR ...]; later generators do not see
earlier values.  PATTERN is a symbol or a `seq-let' vector.  An error in
BODY, a failed `should' included, counts as a failure."
  (declare (indent 1))
  (let* ((pairs (test-check-gen--binding-pairs bindings "for-all"))
         (args (mapcar (lambda (_) (make-symbol "arg")) pairs)))
    `(test-check-prop-for-all*
      (list ,@(mapcar #'cadr pairs))
      (lambda ,args ,(test-check-prop--bind pairs args body)))))

(provide 'test-check-prop)
;;; test-check-prop.el ends here

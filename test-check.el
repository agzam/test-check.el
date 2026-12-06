;;; test-check.el --- Generative testing after Clojure's test.check -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: December 04, 2026
;; Version: 0.1.0
;; Keywords: lisp tools
;; Homepage: https://github.com/agzam/test-check.el
;; Package-Requires: ((emacs "29.1"))
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Generative testing with the names and behavior of Clojure's test.check:
;; generators that shrink failing cases, `test-check-quick-check', and
;; `test-check-defspec', which defines an ERT test.  Shorthands such as
;; ("gen/" . "test-check-gen-") let Clojure test code read the same.
;;
;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'test-check-random)
(require 'test-check-rose)
(require 'test-check-gen)
(require 'test-check-prop)

(defgroup test-check nil
  "Generative testing after Clojure's test.check."
  :group 'lisp
  :prefix "test-check-")

(defun test-check--elapsed-ms (start)
  "Return the milliseconds since START, a `float-time' value."
  (thread-last (- (float-time) start) (* 1000) truncate))

(defun test-check--shrink (rose reporter-fn)
  "Return the :shrunk plist for ROSE, a failing trial, and its smallest failure.
The walk takes the first failing child until none fails.  REPORTER-FN gets
a :shrink-step plist for each smaller failure."
  (let ((start (float-time)))
    (named-let walk ((best rose)
                     (children (test-check-rose-lazy-children rose))
                     (visited 0)
                     (depth 0))
      (if-let* ((cell (test-check-rose--force children)))
          (let* ((child (car cell))
                 (outcome (test-check-rose-root child)))
            (if (plist-get outcome :pass?)
                (walk best (cdr cell) (1+ visited) depth)
              (funcall reporter-fn
                       (list :type :shrink-step
                             :shrinking (list :args (plist-get outcome :args)
                                              :depth (1+ depth)
                                              :pass? nil
                                              :result (plist-get outcome :result)
                                              :result-data nil
                                              :smallest (plist-get outcome :args)
                                              :total-nodes-visited (1+ visited))))
              (walk child (test-check-rose-lazy-children child) (1+ visited) (1+ depth))))
        (let ((outcome (test-check-rose-root best)))
          (list :depth depth
                :pass? nil
                :result (plist-get outcome :result)
                :result-data nil
                :smallest (plist-get outcome :args)
                :time-shrinking-ms (test-check--elapsed-ms start)
                :total-nodes-visited visited))))))

(defun test-check--failure (rose num-tests size seed start reporter-fn)
  "Return the result plist for ROSE, the trial that failed at NUM-TESTS and SIZE.
SEED and START, a `float-time' value, describe the run; REPORTER-FN gets
the :failure and :shrunk plists."
  (let* ((outcome (test-check-rose-root rose))
         (failure (list :fail (plist-get outcome :args)
                        :failed-after-ms (test-check--elapsed-ms start)
                        :failing-size size
                        :num-tests num-tests
                        :pass? nil
                        :result (plist-get outcome :result)
                        :result-data nil
                        :seed seed)))
    (funcall reporter-fn (append (list :type :failure) failure))
    (let ((result (append failure (list :shrunk (test-check--shrink rose reporter-fn)))))
      (funcall reporter-fn (append (list :type :shrunk) result))
      result)))

(cl-defun test-check-quick-check (num-tests property &key seed (max-size 200) reporter-fn)
  "Run PROPERTY NUM-TESTS times and return a result plist.
SEED, an integer, reproduces a run; the size grows from 0 to MAX-SIZE (200).
REPORTER-FN gets a plist at each :trial, :failure, :shrink-step, :shrunk and
:complete.  A failure adds :fail and :shrunk, with :smallest, to the result."
  (test-check-gen--check property "quick-check")
  (let ((seed (or seed (thread-last (float-time) (* 1000) truncate)))
        (report (or reporter-fn #'ignore))
        (start (float-time)))
    (named-let trial ((i 0) (rnd (test-check-random-make seed)))
      (if (= i num-tests)
          (let ((result (list :num-tests num-tests
                              :pass? t
                              :result t
                              :seed seed
                              :time-elapsed-ms (test-check--elapsed-ms start))))
            (funcall report (append (list :type :complete) result))
            result)
        (pcase-let* ((`(,r1 . ,r2) (test-check-random-split rnd))
                     (size (mod i (max 1 max-size)))
                     (rose (test-check-gen--call property r1 size))
                     (outcome (test-check-rose-root rose)))
          (if (not (plist-get outcome :pass?))
              (test-check--failure rose (1+ i) size seed start report)
            (funcall report (list :type :trial
                                  :args (plist-get outcome :args)
                                  :num-tests (1+ i)
                                  :num-tests-total num-tests
                                  :seed seed
                                  :pass? t
                                  :result (plist-get outcome :result)
                                  :result-data nil))
            (trial (1+ i) r2)))))))

;;;; Running properties in tests

(define-obsolete-variable-alias 'test-check-ert-default-test-count
  'test-check-default-test-count "0.2.0")

(defcustom test-check-default-test-count 100
  "Trial count of a `test-check-defspec' or `test-check-checking' that names none."
  :type 'natnum
  :group 'test-check)

(defun test-check--quote-options (options)
  "Return the form of OPTIONS, a macro argument; a keyword-headed list is quoted."
  (if (and (consp options) (keywordp (car options)))
      (list 'quote options)
    options))

(defun test-check--run (options property &optional times quick-check-args)
  "Run PROPERTY with `test-check-quick-check' and return the result.
OPTIONS is a trial count or a plist of :num-tests, :seed, :max-size and
:reporter-fn.  TIMES and QUICK-CHECK-ARGS override it."
  (let ((opts (if (integerp options) (list :num-tests options) options)))
    (apply #'test-check-quick-check
           (or times (plist-get opts :num-tests) test-check-default-test-count)
           property
           (append quick-check-args
                   (seq-mapcat (lambda (key)
                                 (and (plist-member opts key) (list key (plist-get opts key))))
                               '(:seed :max-size :reporter-fn))))))

(defun test-check--should-data (outcome)
  "Return the plist of OUTCOME if it is a failed ERT `should', else nil.
The plist leaves out the form as written and a nil :value."
  (pcase outcome
    (`(ert-test-failed ((,(or 'should 'should-not 'should-error) . ,_) . ,plist))
     (seq-mapcat (lambda (pair)
                   (unless (and (eq (car pair) :value) (null (cadr pair))) pair))
                 (seq-partition plist 2)))))

(defun test-check--report-data (name result)
  "Return the plist that reports RESULT, a failed run of the check NAME."
  (let* ((shrunk (plist-get result :shrunk))
         (outcome (plist-get shrunk :result)))
    (append (list :checking name
                  :smallest (plist-get shrunk :smallest)
                  :seed (plist-get result :seed))
            (or (test-check--should-data outcome) (list :result outcome)))))

(defun test-check--print (x)
  "Return X printed readably on one line, control characters escaped.
C1 controls, which `print-escape-control-characters' leaves raw and a
terminal hides, become \\uXXXX."
  (let ((print-escape-newlines t)
        (print-escape-control-characters t)
        (print-length nil)
        (print-level nil))
    (replace-regexp-in-string "[\u0080-\u009f]"
                              (lambda (c) (format "\\u%04x" (string-to-char c)))
                              (prin1-to-string x) t t)))

(defun test-check--outcome-text (outcome)
  "Return the text that describes OUTCOME, the result of the smallest failure."
  (cond ((and (eq (car-safe outcome) 'buttercup-failed) (stringp (cdr outcome)))
         (cdr outcome))
        ((and (consp outcome) (symbolp (car outcome)) (get (car outcome) 'error-conditions))
         (error-message-string outcome))
        (t (concat "the property returned " (test-check--print outcome)))))

(defun test-check--report-text (name result)
  "Return the text that reports RESULT, a failed run of the check NAME."
  (let ((shrunk (plist-get result :shrunk)))
    (format "%s failed after %d tests, seed %d\nsmallest: %s\n%s"
            name (plist-get result :num-tests) (plist-get result :seed)
            (test-check--print (plist-get shrunk :smallest))
            (test-check--outcome-text (plist-get shrunk :result)))))

(defun test-check--fail (name result)
  "Fail the running ERT test or buttercup spec with RESULT of the check NAME.
Outside both, signal an error with the same report."
  (cond ((ert-running-test) (ert-fail (test-check--report-data name result)))
        ((get 'buttercup-failed 'error-conditions)
         (signal 'buttercup-failed (test-check--report-text name result)))
        (t (error "%s" (test-check--report-text name result)))))

(defun test-check-checking* (name options property)
  "Run PROPERTY and fail the running ERT test or buttercup spec if it fails.
NAME labels the report of the smallest failure; OPTIONS is a trial count or
a plist of :num-tests, :seed, :max-size and :reporter-fn.  Return the
`test-check-quick-check' result."
  (let ((result (test-check--run options property)))
    (unless (plist-get result :pass?)
      (test-check--fail name result))
    result))

(defmacro test-check-checking (name options bindings &rest body)
  "Check that BODY signals no error for values from BINDINGS, in a test.
NAME labels the report; OPTIONS is a trial count or an unquoted plist as in
`test-check-checking*'; BINDINGS as in `test-check-prop-for-all'.  A failed
`should' or `expect' in BODY fails the test; BODY's value is ignored."
  (declare (indent 3))
  `(test-check-checking* ,name ,(test-check--quote-options options)
                         (test-check-prop-for-all ,bindings ,@body t)))

(provide 'test-check)
;;; test-check.el ends here
